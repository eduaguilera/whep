.make_rising_carcass_fixture <- function() {
  years <- 1961:2020
  n <- length(years)
  esp_cattle <- seq(160, 300, length.out = n)
  fra_cattle <- seq(210, 360, length.out = n)
  esp_swine <- seq(65, 92, length.out = n)

  dplyr::bind_rows(
    tibble::tibble(
      polity_code = "ESP-1800-2025",
      species = "Cattle",
      year = years,
      carcass_weight_kg = esp_cattle
    ),
    tibble::tibble(
      polity_code = "FRA-1919-2025",
      species = "Cattle",
      year = years,
      carcass_weight_kg = fra_cattle
    ),
    tibble::tibble(
      polity_code = "ESP-1800-2025",
      species = "Swine",
      year = years,
      carcass_weight_kg = esp_swine
    )
  )
}

testthat::test_that("reference-window normalization holds to <1e-12", {
  testthat::skip_if_not_installed("pointblank")

  slaughter <- .make_rising_carcass_fixture()
  # Add asymmetric variation inside 2015:2019 so mean != median.
  bump <- slaughter$polity_code == "ESP-1800-2025" &
    slaughter$species == "Cattle" &
    slaughter$year == 2019L
  slaughter$carcass_weight_kg[bump] <- 345

  for (sw in c(1L, 3L)) {
    res <- build_animal_mass_index(
      slaughter,
      ref_years = 2015:2019,
      smooth_window = sw
    )

    pointblank::expect_col_exists(
      res,
      columns = c(
        "polity_code",
        "species",
        "year",
        "carcass_weight_kg",
        "ref_carcass_weight_kg",
        "mass_index",
        "mass_index_clamped",
        "anchor_scope",
        "method_animal_mass"
      )
    )
    pointblank::expect_col_vals_in_set(
      res,
      columns = "anchor_scope",
      set = "polity"
    )
    pointblank::expect_col_vals_in_set(
      res,
      columns = "method_animal_mass",
      set = "carcass_index"
    )
    pointblank::expect_col_vals_not_null(
      res,
      columns = c("mass_index", "mass_index_clamped", "ref_carcass_weight_kg")
    )

    ref_means <- res |>
      dplyr::filter(.data$year %in% 2015:2019) |>
      dplyr::summarise(
        mean_idx = mean(.data$mass_index),
        .by = c("polity_code", "species")
      )
    testthat::expect_lt(max(abs(ref_means$mean_idx - 1)), 1e-12)
  }
})

testthat::test_that("mass_index is strictly invariant to dressing-percentage rescaling", {
  slaughter <- .make_rising_carcass_fixture()
  rescaled <- slaughter |>
    dplyr::mutate(
      carcass_weight_kg = dplyr::if_else(
        .data$species == "Cattle",
        .data$carcass_weight_kg * (0.55 / 0.48),
        .data$carcass_weight_kg * (0.75 / 0.82)
      )
    )

  for (sw in c(1L, 3L)) {
    idx_orig <- build_animal_mass_index(slaughter, smooth_window = sw)
    idx_scaled <- build_animal_mass_index(rescaled, smooth_window = sw)

    testthat::expect_lt(
      max(abs(idx_scaled$mass_index - idx_orig$mass_index)),
      1e-12
    )
    testthat::expect_identical(
      idx_scaled$mass_index_clamped,
      idx_orig$mass_index_clamped
    )
  }
})

testthat::test_that("carcass weight derives from meat_production_t and slaughtered_heads and resolves code keys", {
  direct <- tibble::tribble(
    ~polity_code,    ~species, ~year, ~carcass_weight_kg,
    "ESP-1800-2025", "Cattle", 2015L, 250,
    "ESP-1800-2025", "Cattle", 2016L, 260,
    "ESP-1800-2025", "Cattle", 2017L, 270,
    "ESP-1800-2025", "Cattle", 2018L, 280,
    "ESP-1800-2025", "Cattle", 2019L, 290
  )
  ratio_tbl <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~meat_production_t, ~slaughtered_heads,
    203L,       867L,            2015L, 25000,              100000,
    203L,       867L,            2016L, 26000,              100000,
    203L,       867L,            2017L, 27000,              100000,
    203L,       867L,            2018L, 28000,              100000,
    203L,       867L,            2019L, 29000,              100000
  )

  idx_direct <- build_animal_mass_index(direct)
  idx_ratio <- build_animal_mass_index(ratio_tbl)

  testthat::expect_identical(idx_ratio$polity_code, idx_direct$polity_code)
  testthat::expect_identical(idx_ratio$species, idx_direct$species)
  testthat::expect_lt(
    max(abs(idx_ratio$carcass_weight_kg - idx_direct$carcass_weight_kg)),
    1e-12
  )
  testthat::expect_lt(
    max(abs(idx_ratio$mass_index - idx_direct$mass_index)),
    1e-12
  )

  cbs_tbl <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~year, ~carcass_weight_kg,
    "ESP-1800-2025", 976L,           2015L, 12,
    "ESP-1800-2025", 976L,           2016L, 13,
    "ESP-1800-2025", 976L,           2017L, 14
  )
  idx_cbs <- build_animal_mass_index(cbs_tbl, ref_years = 2015:2017)
  testthat::expect_identical(unique(idx_cbs$species), "Sheep")
})

testthat::test_that("smoothing suppresses isolated spikes without leaking across gaps or overwriting raw weights", {
  slaughter <- tibble::tribble(
    ~polity_code,    ~species, ~year, ~carcass_weight_kg,
    "ESP-1800-2025", "Cattle", 1900L, 110,
    "ESP-1800-2025", "Cattle", 1961L, 200,
    "ESP-1800-2025", "Cattle", 1962L, 200,
    "ESP-1800-2025", "Cattle", 1963L, 950,
    "ESP-1800-2025", "Cattle", 1964L, 200,
    "ESP-1800-2025", "Cattle", 1965L, 200,
    "ESP-1800-2025", "Cattle", 1966L, NA_real_,
    "ESP-1800-2025", "Cattle", 1967L, 240,
    "ESP-1800-2025", "Cattle", 2015L, 250,
    "ESP-1800-2025", "Cattle", 2016L, 250,
    "ESP-1800-2025", "Cattle", 2017L, 250
  )

  res <- build_animal_mass_index(
    slaughter,
    ref_years = 2015:2017,
    smooth_window = 3L
  )

  # Pre-1961 isolated year 1900 is untouched by 1961, and vice versa.
  row_1900 <- res[res$year == 1900L, ]
  row_1961 <- res[res$year == 1961L, ]
  testthat::expect_equal(row_1900$mass_index, 110 / 250, tolerance = 1e-12)
  testthat::expect_equal(row_1961$mass_index, 200 / 250, tolerance = 1e-12)

  # Single-year spike in 1963 is removed from mass_index, raw weight kept.
  row_1963 <- res[res$year == 1963L, ]
  testthat::expect_equal(row_1963$carcass_weight_kg, 950)
  testthat::expect_equal(row_1963$mass_index, 200 / 250, tolerance = 1e-12)
  testthat::expect_false(row_1963$mass_index_clamped)

  # NA row in 1966 stays NA and isolates 1965 from 1967 even with window = 5L.
  res5 <- build_animal_mass_index(
    slaughter,
    ref_years = 2015:2017,
    smooth_window = 5L
  )
  testthat::expect_true(is.na(res5$mass_index[res5$year == 1966L]))
  testthat::expect_identical(
    res5$method_animal_mass[res5$year == 1966L],
    "constant_tam"
  )
  testthat::expect_equal(
    res5$mass_index[res5$year == 1967L],
    240 / 250,
    tolerance = 1e-12
  )
})

testthat::test_that("extreme ratios clamp to bounds and flag mass_index_clamped", {
  slaughter <- tibble::tribble(
    ~polity_code,    ~species, ~year, ~carcass_weight_kg,
    "ESP-1800-2025", "Cattle", 1961L, 40,
    "ESP-1800-2025", "Cattle", 1962L, 40,
    "ESP-1800-2025", "Cattle", 1963L, 40,
    "ESP-1800-2025", "Cattle", 1990L, 700,
    "ESP-1800-2025", "Cattle", 1991L, 700,
    "ESP-1800-2025", "Cattle", 1992L, 700,
    "ESP-1800-2025", "Cattle", 2015L, 250,
    "ESP-1800-2025", "Cattle", 2016L, 250,
    "ESP-1800-2025", "Cattle", 2017L, 250
  )

  res <- build_animal_mass_index(
    slaughter,
    ref_years = 2015:2017,
    bounds = c(0.3, 2.0),
    smooth_window = 3L
  )

  testthat::expect_equal(
    res$mass_index[res$year %in% 1961:1963],
    rep(0.3, 3L)
  )
  testthat::expect_true(all(res$mass_index_clamped[res$year %in% 1961:1963]))
  testthat::expect_equal(
    res$mass_index[res$year %in% 1990:1992],
    rep(2.0, 3L)
  )
  testthat::expect_true(all(res$mass_index_clamped[res$year %in% 1990:1992]))
  testthat::expect_false(any(res$mass_index_clamped[res$year %in% 2015:2017]))
})

testthat::test_that("missing ref_years stay unanchored by default and support explicit region_median fallback", {
  slaughter <- tibble::tribble(
    ~polity_code,    ~species, ~year, ~carcass_weight_kg,
    "ESP-1800-2025", "Cattle", 2015L, 260,
    "ESP-1800-2025", "Cattle", 2016L, 260,
    "ESP-1800-2025", "Cattle", 2017L, 260,
    "FRA-1919-2025", "Cattle", 2015L, 340,
    "FRA-1919-2025", "Cattle", 2016L, 340,
    "FRA-1919-2025", "Cattle", 2017L, 340,
    # DEU has only 2 obs in ref_years (< min_obs = 3)
    "DEU-1990-2025", "Cattle", 1995L, 240,
    "DEU-1990-2025", "Cattle", 2015L, 300,
    "DEU-1990-2025", "Cattle", 2016L, 300,
    # USA is alone in North America and has < min_obs in ref_years
    "USA-1800-2025", "Cattle", 1995L, 310,
    "USA-1800-2025", "Cattle", 2015L, 370
  )

  res_none <- build_animal_mass_index(
    slaughter,
    ref_years = 2015:2017,
    min_obs = 3L,
    anchor_fallback = "none"
  )
  deu_none <- res_none[res_none$polity_code == "DEU-1990-2025", ]
  testthat::expect_true(all(deu_none$anchor_scope == "missing_ref"))
  testthat::expect_true(all(is.na(deu_none$ref_carcass_weight_kg)))
  testthat::expect_true(all(is.na(deu_none$mass_index)))
  testthat::expect_true(all(deu_none$method_animal_mass == "constant_tam"))
  testthat::expect_false(any(deu_none$mass_index_clamped))

  res_reg <- build_animal_mass_index(
    slaughter,
    ref_years = 2015:2017,
    min_obs = 3L,
    anchor_fallback = "region_median"
  )
  deu_reg <- res_reg[res_reg$polity_code == "DEU-1990-2025", ]
  testthat::expect_true(all(deu_reg$anchor_scope == "region_median"))
  testthat::expect_equal(unique(deu_reg$ref_carcass_weight_kg), 300)
  testthat::expect_equal(
    deu_reg$mass_index[deu_reg$year == 1995L],
    240 / 300,
    tolerance = 1e-12
  )
  testthat::expect_true(all(deu_reg$method_animal_mass == "carcass_index"))

  usa_reg <- res_reg[res_reg$polity_code == "USA-1800-2025", ]
  testthat::expect_true(all(usa_reg$anchor_scope == "missing_ref"))
  testthat::expect_true(all(is.na(usa_reg$mass_index)))
})

testthat::test_that("zero, negative, and non-finite slaughter values warn and yield NA without Inf or NaN", {
  bad_ratio <- tibble::tribble(
    ~polity_code,    ~species, ~year, ~meat_production_t, ~slaughtered_heads,
    "ESP-1800-2025", "Cattle", 1961L, 100,                0,
    "ESP-1800-2025", "Cattle", 1962L, 100,                -50,
    "ESP-1800-2025", "Cattle", 1963L, -10,                100,
    "ESP-1800-2025", "Cattle", 1964L, Inf,                100,
    "ESP-1800-2025", "Cattle", 2015L, 25000,              100000,
    "ESP-1800-2025", "Cattle", 2016L, 25000,              100000,
    "ESP-1800-2025", "Cattle", 2017L, 25000,              100000
  )

  testthat::expect_warning(
    res <- build_animal_mass_index(bad_ratio, ref_years = 2015:2017),
    class = "whep_warn_invalid_slaughter"
  )
  bad_rows <- res[res$year %in% 1961:1964, ]
  testthat::expect_true(all(is.na(bad_rows$carcass_weight_kg)))
  testthat::expect_false(any(is.nan(bad_rows$carcass_weight_kg)))
  testthat::expect_false(any(is.infinite(bad_rows$carcass_weight_kg)))
  testthat::expect_true(all(is.na(bad_rows$mass_index)))
  testthat::expect_true(all(bad_rows$method_animal_mass == "constant_tam"))
  testthat::expect_equal(unique(res$ref_carcass_weight_kg), 250)

  bad_direct <- tibble::tribble(
    ~polity_code,    ~species, ~year, ~carcass_weight_kg,
    "ESP-1800-2025", "Cattle", 1961L, -20,
    "ESP-1800-2025", "Cattle", 2015L, 250,
    "ESP-1800-2025", "Cattle", 2016L, 250,
    "ESP-1800-2025", "Cattle", 2017L, 250
  )
  testthat::expect_warning(
    res_direct <- build_animal_mass_index(bad_direct, ref_years = 2015:2017),
    class = "whep_warn_invalid_slaughter"
  )
  testthat::expect_true(is.na(res_direct$mass_index[res_direct$year == 1961L]))
})

testthat::test_that("scale_animal_mass_by_year method = constant preserves base mass bit-for-bit", {
  panel <- tibble::tribble(
    ~polity_code,    ~species, ~year, ~tam_kg, ~nrate_kg_n_1000kg_day, ~nex_kg_n_head_yr,
    "ESP-1800-2025", "Cattle", 1850L, 405,     0.42,                   62.0865,
    "ESP-1800-2025", "Cattle", 1961L, 405,     0.42,                   62.0865,
    "ESP-1800-2025", "Cattle", 2017L, 405,     0.42,                   62.0865
  )

  out_panel <- scale_animal_mass_by_year(panel)
  testthat::expect_identical(out_panel$tam_kg, panel$tam_kg)
  testthat::expect_identical(out_panel$nex_kg_n_head_yr, panel$nex_kg_n_head_yr)
  testthat::expect_equal(out_panel$mass_index, rep(1, nrow(panel)))
  testthat::expect_identical(
    out_panel$method_animal_mass,
    rep("constant", nrow(panel))
  )

  out_ipcc <- scale_animal_mass_by_year(whep::ipcc_n_excretion_tier1)
  testthat::expect_identical(
    out_ipcc$tam_kg,
    whep::ipcc_n_excretion_tier1$tam_kg
  )
  testthat::expect_identical(
    out_ipcc$nex_kg_n_head_yr,
    whep::ipcc_n_excretion_tier1$nex_kg_n_head_yr
  )
  testthat::expect_true(all(out_ipcc$method_animal_mass == "constant"))

  out_gleam <- scale_animal_mass_by_year(whep::gleam_animal_weights)
  testthat::expect_identical(
    out_gleam$weight_kg,
    whep::gleam_animal_weights$weight_kg
  )
  testthat::expect_true(all(out_gleam$method_animal_mass == "constant"))
})

testthat::test_that("rising 1961-2020 carcass weight lowers 1961 mass and proportional IPCC N excretion", {
  slaughter <- .make_rising_carcass_fixture() |>
    dplyr::filter(
      .data$polity_code == "ESP-1800-2025",
      .data$species == "Cattle"
    )
  idx <- build_animal_mass_index(slaughter, ref_years = 2015:2019)

  we_other <- whep::ipcc_n_excretion_tier1 |>
    dplyr::filter(
      .data$region == "Western Europe",
      .data$category == "Other Cattle"
    )

  panel <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    species = "Cattle",
    year = 1961:2020,
    heads = 1e6,
    tam_kg = we_other$tam_kg,
    nrate_kg_n_1000kg_day = we_other$nrate_kg_n_1000kg_day,
    nex_kg_n_head_yr = we_other$nex_kg_n_head_yr
  )

  const <- scale_animal_mass_by_year(panel, method = "constant")
  varying <- scale_animal_mass_by_year(
    panel,
    mass_index = idx,
    method = "carcass_index"
  )

  # Reference-window mean index equals 1.0, and 1961 index is well below 1.0.
  idx_1961 <- varying$mass_index[varying$year == 1961L]
  ref_mean <- mean(varying$mass_index[varying$year %in% 2015:2019])
  testthat::expect_lt(idx_1961, 0.60)
  testthat::expect_lt(abs(ref_mean - 1), 1e-12)

  # 1961 implied mass and N excretion are lower than constant TAM.
  testthat::expect_lt(
    varying$tam_kg[varying$year == 1961L],
    const$tam_kg[const$year == 1961L]
  )
  testthat::expect_lt(
    varying$nex_kg_n_head_yr[varying$year == 1961L],
    const$nex_kg_n_head_yr[const$year == 1961L]
  )

  # Exact IPCC 2019 Equation 10.30 invariant in every year.
  eq_10_30 <- varying$nrate_kg_n_1000kg_day * varying$tam_kg / 1000 * 365
  testthat::expect_lt(max(abs(varying$nex_kg_n_head_yr - eq_10_30)), 1e-12)

  # Cumulative 1961-2020 excretion on fixed heads is strictly lower than constant.
  cum_const <- sum(const$heads * const$nex_kg_n_head_yr)
  cum_varying <- sum(varying$heads * varying$nex_kg_n_head_yr)
  testthat::expect_lt(cum_varying, cum_const)
})

testthat::test_that("all three pre_index_policy modes work on 1850-2020 panels with no silent forward carry or dairy bleed", {
  slaughter <- .make_rising_carcass_fixture() |>
    dplyr::filter(
      .data$polity_code == "ESP-1800-2025",
      .data$species == "Cattle",
      .data$year != 1975L
    )
  idx <- build_animal_mass_index(slaughter, ref_years = 2015:2019)
  idx_1961 <- idx$mass_index[idx$year == 1961L]

  panel <- tibble::tribble(
    ~polity_code,    ~species,       ~year, ~tam_kg,
    "ESP-1800-2025", "Cattle",       1850L, 405,
    "ESP-1800-2025", "Cattle",       1900L, 405,
    "ESP-1800-2025", "Cattle",       1960L, 405,
    "ESP-1800-2025", "Cattle",       1961L, 405,
    "ESP-1800-2025", "Cattle",       1975L, 405,
    "ESP-1800-2025", "Cattle",       2017L, 405,
    "ESP-1800-2025", "Cattle",       2025L, 405,
    "ESP-1800-2025", "Dairy Cattle", 1961L, 600,
    "ESP-1800-2025", "Dairy Cattle", 2017L, 600
  )

  # 1. constant_flagged
  out_cf <- scale_animal_mass_by_year(
    panel,
    idx,
    method = "carcass_index",
    pre_index_policy = "constant_flagged"
  )
  pre <- out_cf$species == "Cattle" & out_cf$year < 1961L
  obs <- out_cf$species == "Cattle" & out_cf$year %in% c(1961L, 2017L)
  unidx <- out_cf$species == "Dairy Cattle" |
    (out_cf$species == "Cattle" & out_cf$year %in% c(1975L, 2025L))

  testthat::expect_equal(out_cf$tam_kg[pre], rep(405, 3L))
  testthat::expect_true(all(
    out_cf$method_animal_mass[pre] == "constant_pre_index"
  ))
  testthat::expect_true(all(out_cf$method_animal_mass[obs] == "carcass_index"))
  testthat::expect_equal(
    out_cf$tam_kg[out_cf$species == "Cattle" & out_cf$year == 1961L],
    405 * idx_1961,
    tolerance = 1e-12
  )
  testthat::expect_equal(out_cf$tam_kg[unidx], panel$tam_kg[unidx])
  testthat::expect_true(all(
    out_cf$method_animal_mass[unidx] == "constant_no_index"
  ))

  # 2. carry_first
  out_carry <- scale_animal_mass_by_year(
    panel,
    idx,
    method = "carcass_index",
    pre_index_policy = "carry_first"
  )
  testthat::expect_equal(
    out_carry$tam_kg[pre],
    rep(405 * idx_1961, 3L),
    tolerance = 1e-12
  )
  testthat::expect_true(
    all(out_carry$method_animal_mass[pre] == "carried_earliest_index")
  )
  testthat::expect_true(all(
    out_carry$method_animal_mass[obs] == "carcass_index"
  ))
  # Interior gap 1975, post-archive 2025, and unindexed Dairy Cattle are never carried forward.
  testthat::expect_true(all(is.na(out_carry$tam_kg[unidx])))
  testthat::expect_true(all(
    out_carry$method_animal_mass[unidx] == "missing_index"
  ))

  # 3. na
  out_na <- scale_animal_mass_by_year(
    panel,
    idx,
    method = "carcass_index",
    pre_index_policy = "na"
  )
  testthat::expect_true(all(is.na(out_na$tam_kg[pre])))
  testthat::expect_true(all(out_na$method_animal_mass[pre] == "missing_index"))
  testthat::expect_true(all(out_na$method_animal_mass[obs] == "carcass_index"))
  testthat::expect_true(all(is.na(out_na$tam_kg[unidx])))
  testthat::expect_true(all(
    out_na$method_animal_mass[unidx] == "missing_index"
  ))
})

testthat::test_that("scale_animal_mass_by_year supports gleam_animal_weights, ipcc_n_excretion_tier1, and live_weight_kg", {
  slaughter <- tibble::tribble(
    ~polity_code,    ~species, ~year, ~carcass_weight_kg,
    "ESP-1800-2025", "Cattle", 1961L, 180,
    "ESP-1800-2025", "Cattle", 2015L, 270,
    "ESP-1800-2025", "Cattle", 2016L, 270,
    "ESP-1800-2025", "Cattle", 2017L, 270,
    "ESP-1800-2025", "Sheep",  1961L, 10,
    "ESP-1800-2025", "Sheep",  2015L, 15,
    "ESP-1800-2025", "Sheep",  2016L, 15,
    "ESP-1800-2025", "Sheep",  2017L, 15
  )
  idx <- build_animal_mass_index(slaughter, ref_years = 2015:2017)

  # Direct region-only gleam_animal_weights (Western Europe Cattle)
  gleam_we <- whep::gleam_animal_weights |>
    dplyr::filter(.data$region == "Western Europe", .data$species == "Cattle")
  scaled_gleam <- scale_animal_mass_by_year(
    gleam_we,
    idx,
    method = "carcass_index"
  )
  testthat::expect_equal(nrow(scaled_gleam), nrow(gleam_we) * 4L)
  testthat::expect_true(all(scaled_gleam$polity_code == "ESP-1800-2025"))
  testthat::expect_equal(
    scaled_gleam$weight_kg[
      scaled_gleam$year == 1961L & scaled_gleam$cohort == "Fattening"
    ],
    400 * (180 / 270),
    tolerance = 1e-12
  )

  # Direct region-only ipcc_n_excretion_tier1 (Western Europe Sheep)
  ipcc_sheep <- whep::ipcc_n_excretion_tier1 |>
    dplyr::filter(.data$region == "Western Europe", .data$category == "Sheep")
  scaled_ipcc <- scale_animal_mass_by_year(
    ipcc_sheep,
    idx,
    method = "carcass_index"
  )
  testthat::expect_equal(
    scaled_ipcc$tam_kg[scaled_ipcc$year == 1961L],
    ipcc_sheep$tam_kg * (10 / 15),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    scaled_ipcc$nex_kg_n_head_yr[scaled_ipcc$year == 1961L],
    ipcc_sheep$nex_kg_n_head_yr * (10 / 15),
    tolerance = 1e-12
  )

  # live_weight_kg panel with year-less polity base table
  lw_base <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    species = "Cattle",
    live_weight_kg = 500
  )
  scaled_lw <- scale_animal_mass_by_year(
    lw_base,
    idx,
    method = "carcass_index"
  )
  testthat::expect_equal(
    scaled_lw$live_weight_kg[scaled_lw$year == 1961L],
    500 * (180 / 270),
    tolerance = 1e-12
  )
})

testthat::test_that("empty inputs return typed zero-row tibbles", {
  empty_slaughter <- tibble::tibble(
    polity_code = character(),
    species = character(),
    year = integer(),
    carcass_weight_kg = double()
  )
  res_idx <- build_animal_mass_index(empty_slaughter)
  testthat::expect_equal(nrow(res_idx), 0L)
  testthat::expect_identical(
    names(res_idx),
    c(
      "polity_code",
      "species",
      "year",
      "carcass_weight_kg",
      "ref_carcass_weight_kg",
      "mass_index",
      "mass_index_clamped",
      "anchor_scope",
      "method_animal_mass"
    )
  )

  empty_base <- tibble::tibble(
    polity_code = character(),
    species = character(),
    year = integer(),
    tam_kg = double()
  )
  out_const <- scale_animal_mass_by_year(empty_base, method = "constant")
  testthat::expect_equal(nrow(out_const), 0L)
  testthat::expect_true(all(
    c("mass_index", "method_animal_mass") %in% names(out_const)
  ))

  out_var <- scale_animal_mass_by_year(
    empty_base,
    mass_index = res_idx,
    method = "carcass_index"
  )
  testthat::expect_equal(nrow(out_var), 0L)
  testthat::expect_true(all(
    c("mass_index", "method_animal_mass") %in% names(out_var)
  ))
})

testthat::test_that("missing columns, duplicate keys, invalid enums, and invalid args abort cleanly", {
  # Missing columns in slaughter_data
  testthat::expect_error(
    build_animal_mass_index(tibble::tibble(year = 2015L)),
    class = "whep_error_schema_violation"
  )

  # Invalid enum on anchor_fallback
  valid_slaughter <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    species = "Cattle",
    year = 2015:2017,
    carcass_weight_kg = c(250, 260, 270)
  )
  testthat::expect_error(
    build_animal_mass_index(
      valid_slaughter,
      ref_years = 2015:2017,
      anchor_fallback = "guess"
    ),
    class = "rlang_error"
  )

  # Invalid smooth_window, bounds, and min_obs
  testthat::expect_error(
    build_animal_mass_index(
      valid_slaughter,
      ref_years = 2015:2017,
      smooth_window = 2L
    ),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    build_animal_mass_index(
      valid_slaughter,
      ref_years = 2015:2017,
      bounds = c(1.2, 2.0)
    ),
    class = "whep_error_invalid_arg"
  )
  testthat::expect_error(
    build_animal_mass_index(
      valid_slaughter,
      ref_years = 2015:2016,
      min_obs = 3L
    ),
    class = "whep_error_invalid_arg"
  )

  # Duplicate keys in slaughter_data
  dup_slaughter <- dplyr::bind_rows(valid_slaughter, valid_slaughter[1L, ])
  testthat::expect_error(
    build_animal_mass_index(dup_slaughter, ref_years = 2015:2017),
    class = "whep_error_duplicate_keys"
  )

  # Unmapped item_prod_code / item_cbs_code
  testthat::expect_error(
    build_animal_mass_index(
      tibble::tibble(
        polity_code = "ESP-1800-2025",
        item_prod_code = 99999L,
        year = 2015:2017,
        carcass_weight_kg = c(250, 260, 270)
      ),
      ref_years = 2015:2017
    ),
    class = "whep_error_unmapped_species"
  )

  # scale_animal_mass_by_year errors
  valid_base <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    species = "Cattle",
    year = 2015L,
    tam_kg = 405
  )
  testthat::expect_error(
    scale_animal_mass_by_year(valid_base, method = "bogus"),
    class = "rlang_error"
  )
  testthat::expect_error(
    scale_animal_mass_by_year(
      valid_base,
      method = "carcass_index",
      pre_index_policy = "silent"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    scale_animal_mass_by_year(
      valid_base,
      mass_index = NULL,
      method = "carcass_index"
    ),
    class = "whep_error_missing_mass_index"
  )
  testthat::expect_error(
    scale_animal_mass_by_year(tibble::tibble(
      polity_code = "ESP-1800-2025",
      species = "Cattle"
    )),
    class = "whep_error_schema_violation"
  )

  # Unmatched region join aborts loudly instead of returning silent 0 rows
  idx <- build_animal_mass_index(valid_slaughter, ref_years = 2015:2017)
  other_region <- tibble::tibble(
    region = "Oceania",
    species = "Cattle",
    tam_kg = 359
  )
  testthat::expect_error(
    scale_animal_mass_by_year(other_region, idx, method = "carcass_index"),
    class = "whep_error_unmatched_mass_join"
  )
})

testthat::test_that("vectorized rolling median matches stats::median across window widths and run lengths", {
  # Mix 1-, 2-, 3-, 4-, and long contiguous runs separated by gaps, ties, and NAs.
  slaughter <- tibble::tibble(
    polity_code = c(
      rep("ESP-1800-2025", 16L),
      rep("FRA-1919-2025", 4L),
      NA_character_
    ),
    species = c(rep("Cattle", 16L), rep("Sheep", 4L), "Cattle"),
    year = c(
      1960L,
      1962L,
      1963L,
      1966L,
      1967L,
      1968L,
      1971L,
      1972L,
      1973L,
      1974L,
      2014L,
      2015L,
      2016L,
      2017L,
      2018L,
      2019L,
      2015L,
      2016L,
      2017L,
      2018L,
      2016L
    ),
    carcass_weight_kg = c(
      100,
      110,
      130,
      120,
      300,
      125,
      140,
      140,
      200,
      150,
      250,
      260,
      260,
      275,
      270,
      280,
      20,
      25,
      22,
      24,
      200
    )
  )

  ref_smooth <- function(yrs, cw, w) {
    hw <- (w - 1L) %/% 2L
    out <- rep(NA_real_, length(cw))
    ok <- which(!is.na(cw))
    if (length(ok) == 0L) {
      return(out)
    }
    run_id <- cumsum(c(TRUE, diff(yrs[ok]) > 1L))
    for (r in unique(run_id)) {
      pos <- ok[run_id == r]
      vals <- cw[pos]
      m <- length(vals)
      for (k in seq_len(m)) {
        out[pos[k]] <- stats::median(vals[max(1L, k - hw):min(m, k + hw)])
      }
    }
    out
  }

  for (w in c(1L, 3L, 5L, 7L)) {
    got <- build_animal_mass_index(
      slaughter,
      ref_years = 2015L:2019L,
      smooth_window = w
    )
    esp <- got[got$polity_code == "ESP-1800-2025" & !is.na(got$polity_code), ]
    sm <- ref_smooth(esp$year, esp$carcass_weight_kg, w)
    ref_cw <- mean(sm[esp$year %in% 2015L:2019L])
    exp_idx <- pmin(pmax(sm / ref_cw, 0.3), 2.0)
    testthat::expect_equal(esp$mass_index, exp_idx, tolerance = 1e-12)
    testthat::expect_null(attr(got, ".internal.selfref"))
  }
})

testthat::test_that("scale_animal_mass_by_year matches on sparse wide year spans", {
  # Wide year span triggers the sparse fallback path cleanly.
  idx <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    species = c("Cattle", "Cattle"),
    year = c(1000L, 9000L),
    mass_index = c(0.8, 1.2)
  )
  panel <- tibble::tibble(
    polity_code = rep("ESP-1800-2025", 4L),
    species = rep("Cattle", 4L),
    year = c(900L, 1000L, 2000L, 9000L),
    tam_kg = rep(400, 4L)
  )
  out <- scale_animal_mass_by_year(
    panel,
    idx,
    method = "carcass_index",
    pre_index_policy = "carry_first"
  )
  testthat::expect_equal(out$mass_index, c(0.8, 0.8, NA_real_, 1.2))
  testthat::expect_equal(out$tam_kg, c(320, 320, NA_real_, 480))
  testthat::expect_equal(
    out$method_animal_mass,
    c(
      "carried_earliest_index",
      "carcass_index",
      "missing_index",
      "carcass_index"
    )
  )
})

testthat::test_that("mass index builders preserve restricted provenance without selfref leak", {
  slaughter <- tibble::tribble(
    ~polity_code,    ~species, ~year, ~carcass_weight_kg,
    "ESP-1800-2025", "Cattle", 2015L, 260,
    "ESP-1800-2025", "Cattle", 2016L, 270,
    "ESP-1800-2025", "Cattle", 2017L, 280
  )
  sl_r <- whep::whep_carry_access(
    dplyr::mutate(slaughter, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")

  idx_r <- build_animal_mass_index(sl_r, ref_years = 2015L:2017L)
  testthat::expect_identical(whep::whep_data_access(idx_r), "restricted")
  testthat::expect_null(attr(idx_r, ".internal.selfref"))

  empty_r <- build_animal_mass_index(sl_r[0L, ], ref_years = 2015L:2017L)
  testthat::expect_identical(whep::whep_data_access(empty_r), "restricted")

  panel <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    species = "Cattle",
    year = 2016L,
    tam_kg = 400
  )
  sc_from_idx <- scale_animal_mass_by_year(
    panel,
    idx_r,
    method = "carcass_index"
  )
  testthat::expect_identical(whep::whep_data_access(sc_from_idx), "restricted")
  testthat::expect_null(attr(sc_from_idx, ".internal.selfref"))

  panel_r <- whep::whep_carry_access(
    dplyr::mutate(panel, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  sc_const <- scale_animal_mass_by_year(panel_r, method = "constant")
  testthat::expect_identical(whep::whep_data_access(sc_const), "restricted")
})
