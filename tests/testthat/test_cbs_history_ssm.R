# Offline unit tests for state-space proxy backcasting (`ssm_proxy`), Policy 8
# robust anchoring and opt-in uncertainty, and `classify_panel_cells()`
# structural-zero vs missing-unobserved classification in `R/cbs_history.R`.

.ssm_hist_fixture <- function(shock_1961 = FALSE, with_gdppc = TRUE) {
  yrs <- 1950L:1965L
  n <- length(yrs)
  pop_v <- 1000 * exp(0.02 * (yrs - 1950L))
  gdp_v <- 2000 * exp(0.03 * (yrs - 1950L))
  agri_v <- 100 * exp(0.005 * (yrs - 1950L))
  driver <- if (with_gdppc) pop_v * (gdp_v^0.25) else pop_v
  idx_a <- match(1961L:1965L, yrs)

  food_true <- 500 * (driver / driver[match(1961L, yrs)])
  feed_true <- 150 * (driver / driver[match(1961L, yrs)])
  other_true <- 80 * (driver / driver[match(1961L, yrs)])
  proc_true <- 60 * (driver / driver[match(1961L, yrs)])

  food_a <- food_true[idx_a]
  feed_a <- feed_true[idx_a]
  other_a <- other_true[idx_a]
  proc_a <- proc_true[idx_a]
  if (shock_1961) {
    food_a[1L] <- food_a[1L] * 0.70
    feed_a[1L] <- feed_a[1L] * 0.70
    other_a[1L] <- other_a[1L] * 0.70
    proc_a[1L] <- proc_a[1L] * 0.70
  }

  cbs_raw0 <- dplyr::bind_rows(
    tibble::tibble(
      year = 1961L:1965L,
      polity_code = "ESP-1800-2025",
      area = "Spain",
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      element = "food",
      value = food_a,
      source = "FAOSTAT_FBS_Old",
      fao_flag = "S"
    ),
    tibble::tibble(
      year = 1961L:1965L,
      polity_code = "ESP-1800-2025",
      area = "Spain",
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      element = "feed",
      value = feed_a,
      source = "FAOSTAT_FBS_Old",
      fao_flag = "S"
    ),
    tibble::tibble(
      year = 1961L:1965L,
      polity_code = "ESP-1800-2025",
      area = "Spain",
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      element = "other_uses",
      value = other_a,
      source = "FAOSTAT_FBS_Old",
      fao_flag = "S"
    ),
    tibble::tibble(
      year = 1961L:1965L,
      polity_code = "ESP-1800-2025",
      area = "Spain",
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      element = "processing",
      value = proc_a,
      source = "FAOSTAT_FBS_Old",
      fao_flag = "S"
    ),
    tibble::tibble(
      year = 1961L:1965L,
      polity_code = "ESP-1800-2025",
      area = "Spain",
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      element = "stock_variation",
      value = c(-25, 10, -5, 0, 15),
      source = "FAOSTAT_FBS_Old",
      fao_flag = "A"
    )
  )

  gdp_pop <- tibble::tibble(
    year = yrs,
    polity_code = "ESP-1800-2025",
    pop = pop_v
  )
  if (with_gdppc) {
    gdp_pop$GDPpc <- gdp_v
  }

  inputs <- list(
    primary_cbs_area = tibble::tibble(
      year = integer(0),
      polity_code = character(0),
      item_cbs = character(0),
      item_cbs_code = integer(0),
      area_ha = numeric(0)
    ),
    gdp_pop = gdp_pop,
    land_areas_wide = tibble::tibble(
      year = yrs,
      polity_code = "ESP-1800-2025",
      Cropland = agri_v * 0.5,
      Pasture = agri_v * 0.5,
      agriland = agri_v
    )
  )

  list(
    years = yrs,
    cbs_raw0 = cbs_raw0,
    inputs = inputs,
    truth = list(
      food = food_true,
      feed = feed_true,
      other_uses = other_true,
      processing = proc_true
    )
  )
}

test_that("default backcast_method is legacy and validates arguments across helpers", {
  expect_equal(
    whep:::.cbs_backcast_method_choices(),
    c("legacy", "ssm_proxy")
  )

  fix <- .ssm_hist_fixture()
  res_def <- suppressMessages(whep:::.cbs_extend_historical(
    fix$cbs_raw0,
    fix$inputs,
    fix$years
  ))
  res_leg <- suppressMessages(whep:::.cbs_extend_historical(
    fix$cbs_raw0,
    fix$inputs,
    fix$years,
    backcast_method = "legacy"
  ))
  expect_identical(res_def, res_leg)
  expect_false("value_sd_log" %in% names(res_def))

  expect_error(
    whep:::.cbs_extend_historical(
      fix$cbs_raw0,
      fix$inputs,
      fix$years,
      backcast_method = "unknown"
    ),
    class = "rlang_error"
  )
  expect_error(
    whep:::.cbs_extend_historical(
      fix$cbs_raw0,
      fix$inputs,
      fix$years,
      include_uncertainty = "yes"
    ),
    "include_uncertainty"
  )
  expect_error(
    whep:::.fill_with_proxies(
      tibble::tibble(
        year = 1950L,
        polity_code = "ESP-1800-2025",
        item_cbs = "Wheat and products",
        item_cbs_code = 2511L,
        food = 10
      ),
      fix$inputs$gdp_pop,
      fix$inputs$land_areas_wide,
      backcast_method = "bad"
    ),
    class = "rlang_error"
  )
  expect_error(
    whep:::.finalise_historical(
      tibble::tibble(),
      whep::items_full,
      backcast_method = "bad"
    ),
    class = "rlang_error"
  )
  expect_error(
    whep:::.finalise_historical(
      tibble::tibble(),
      whep::items_full,
      include_uncertainty = NA
    ),
    "include_uncertainty"
  )
})

test_that("ssm_proxy tracks empirical pop*gdppc^0.25 growth and leaves post-1960 untouched", {
  fix <- .ssm_hist_fixture(shock_1961 = FALSE, with_gdppc = TRUE)

  res <- suppressMessages(whep:::.cbs_extend_historical(
    fix$cbs_raw0,
    fix$inputs,
    fix$years,
    backcast_method = "ssm_proxy"
  ))

  # Policy 8: post-1960 observations are 100% untouched.
  post_out <- res |>
    dplyr::filter(.data$year > 1960L) |>
    dplyr::arrange(.data$year, .data$element)
  post_raw <- fix$cbs_raw0 |>
    dplyr::filter(.data$year > 1960L) |>
    dplyr::arrange(.data$year, .data$element)
  expect_equal(post_out$value, post_raw$value, tolerance = 0)
  expect_equal(post_out$source, post_raw$source)
  expect_equal(post_out$fao_flag, post_raw$fao_flag)

  # Pre-1961 backcast recovers true trajectories closely across all 4 destinies.
  pre_idx <- match(1950L:1960L, fix$years)
  for (el in c("food", "feed", "other_uses", "processing")) {
    sub <- res |>
      dplyr::filter(.data$year < 1961L, .data$element == el) |>
      dplyr::arrange(.data$year)
    expect_equal(sub$year, 1950L:1960L)
    expect_equal(sub$value, fix$truth[[el]][pre_idx], tolerance = 1e-2)
    expect_true(all(sub$source == "historical_fill"))
  }

  # Default include_uncertainty = FALSE emits no uncertainty columns.
  expect_false(any(
    c("imputation_status", "value_sd_log", "value_lower", "value_upper") %in%
      names(res)
  ))
})

test_that("ssm_proxy robustly down-weights a -30% 1961 anchor shock while keeping raw 1961 intact", {
  fix <- .ssm_hist_fixture(shock_1961 = TRUE, with_gdppc = TRUE)

  res_leg <- suppressMessages(whep:::.cbs_extend_historical(
    fix$cbs_raw0,
    fix$inputs,
    fix$years,
    backcast_method = "legacy"
  ))
  res_ssm <- suppressMessages(whep:::.cbs_extend_historical(
    fix$cbs_raw0,
    fix$inputs,
    fix$years,
    backcast_method = "ssm_proxy"
  ))

  # Raw 1961 shocked observation stays untouched (Policy 8).
  raw_f61 <- fix$cbs_raw0$value[
    fix$cbs_raw0$year == 1961L & fix$cbs_raw0$element == "food"
  ]
  ssm_f61 <- res_ssm$value[
    res_ssm$year == 1961L & res_ssm$element == "food"
  ]
  expect_identical(ssm_f61, raw_f61)

  # Pre-1961 median abs log error under -30% shock is dramatically lower under ssm_proxy.
  pre_idx <- match(1950L:1960L, fix$years)
  for (el in c("food", "feed", "other_uses", "processing")) {
    truth_v <- fix$truth[[el]][pre_idx]
    leg_v <- res_leg |>
      dplyr::filter(.data$year < 1961L, .data$element == el) |>
      dplyr::arrange(.data$year) |>
      dplyr::pull(.data$value)
    ssm_v <- res_ssm |>
      dplyr::filter(.data$year < 1961L, .data$element == el) |>
      dplyr::arrange(.data$year) |>
      dplyr::pull(.data$value)

    err_leg <- stats::median(abs(log(leg_v / truth_v)))
    err_ssm <- stats::median(abs(log(ssm_v / truth_v)))
    expect_lt(err_ssm, 0.05)
    expect_gt(err_leg, 0.20)
    expect_lt(err_ssm, err_leg * 0.25)
  }
})

test_that("opt-in include_uncertainty attaches Policy 8 columns without moving values", {
  fix <- .ssm_hist_fixture(shock_1961 = FALSE, with_gdppc = TRUE)
  # Add a pre-1961 historical observation to verify observed vs imputed distinction.
  obs_1950 <- tibble::tibble(
    year = 1950L,
    polity_code = "ESP-1800-2025",
    area = "Spain",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    element = "food",
    value = 480,
    source = "historical_test",
    fao_flag = NA_character_
  )
  cbs_in <- dplyr::bind_rows(obs_1950, fix$cbs_raw0)

  plain <- suppressMessages(whep:::.cbs_extend_historical(
    cbs_in,
    fix$inputs,
    fix$years,
    backcast_method = "ssm_proxy",
    include_uncertainty = FALSE
  ))
  unc <- suppressMessages(whep:::.cbs_extend_historical(
    cbs_in,
    fix$inputs,
    fix$years,
    backcast_method = "ssm_proxy",
    include_uncertainty = TRUE
  ))

  unc_cols <- c(
    "imputation_status",
    "value_sd_log",
    "value_lower",
    "value_upper"
  )
  expect_false(any(unc_cols %in% names(plain)))
  expect_true(all(unc_cols %in% names(unc)))
  expect_equal(nrow(unc), nrow(plain))
  expect_equal(unc$value, plain$value, tolerance = 0)

  # Pre-1961 observed row keeps observed value and status.
  f50 <- unc |>
    dplyr::filter(.data$year == 1950L, .data$element == "food")
  expect_equal(f50$value, 480)
  expect_equal(f50$imputation_status, "observed")
  expect_equal(f50$value_sd_log, 0.15, tolerance = 1e-12)
  expect_lt(f50$value_lower, f50$value)
  expect_gt(f50$value_upper, f50$value)

  # SSM-backcast feed widens uncertainty monotonically further back from 1961.
  feed_pre <- unc |>
    dplyr::filter(.data$year < 1961L, .data$element == "feed") |>
    dplyr::arrange(.data$year)
  expect_true(all(feed_pre$imputation_status == "imputed"))
  expect_true(all(is.finite(feed_pre$value_sd_log) & feed_pre$value_sd_log > 0))
  expect_true(all(diff(feed_pre$value_sd_log) < 0))
  expect_true(all(
    feed_pre$value_lower < feed_pre$value &
      feed_pre$value < feed_pre$value_upper
  ))

  # Post-1960 rows carry flag-based reliability SDs; zeros get 0; negatives NA bounds.
  post_food <- unc |>
    dplyr::filter(.data$year == 1961L, .data$element == "food")
  expect_equal(post_food$imputation_status, "observed")
  expect_equal(post_food$value_sd_log, 0.15, tolerance = 1e-12)

  post_sv_neg <- unc |>
    dplyr::filter(.data$year == 1961L, .data$element == "stock_variation")
  expect_equal(post_sv_neg$value, -25)
  expect_equal(post_sv_neg$imputation_status, "observed")
  expect_equal(post_sv_neg$value_sd_log, 0.03, tolerance = 1e-12)
  expect_true(is.na(post_sv_neg$value_lower))
  expect_true(is.na(post_sv_neg$value_upper))

  post_sv_zero <- unc |>
    dplyr::filter(.data$year == 1964L, .data$element == "stock_variation")
  expect_equal(post_sv_zero$imputation_status, "published_zero")
  expect_equal(post_sv_zero$value_sd_log, 0)
  expect_equal(post_sv_zero$value_lower, 0)
  expect_equal(post_sv_zero$value_upper, 0)

  # Legacy + include_uncertainty = TRUE keeps legacy values unchanged.
  leg_plain <- suppressMessages(whep:::.cbs_extend_historical(
    cbs_in,
    fix$inputs,
    fix$years,
    backcast_method = "legacy",
    include_uncertainty = FALSE
  ))
  leg_unc <- suppressMessages(whep:::.cbs_extend_historical(
    cbs_in,
    fix$inputs,
    fix$years,
    backcast_method = "legacy",
    include_uncertainty = TRUE
  ))
  expect_equal(leg_unc$value, leg_plain$value, tolerance = 0)
  expect_true(all(unc_cols %in% names(leg_unc)))
})

test_that("classify_panel_cells in .finalise_historical distinguishes structural zeros from missing cells", {
  # Wheat (Primary crops): seed positive in 1961, missing in 1950 (e.g. no area_ha)
  # -> missing-unobserved (NOT zero-filled under ssm_proxy!).
  # Wheat feed: never positive while balance is active -> structural_zero (0).
  # Bovine Meat (Livestock products): seed is structural_zero (0), production NA -> structural_zero (0).
  # Sugar (Crop products): production NA stays omitted (computed downstream).
  wide_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,            ~item_cbs_code, ~production, ~domestic_supply, ~import, ~export, ~food, ~feed, ~other_uses, ~processing, ~processing_primary, ~seed,
    1950L, "ESP-1800-2025", "Wheat and products", 2511L,          500,         500,              0,       0,       450,   NA,    NA,          NA,          NA,                  NA,
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,          800,         800,              0,       0,       720,   NA,    NA,          NA,          NA,                  40,
    1950L, "ESP-1800-2025", "Bovine Meat",        2731L,          NA,          100,              0,       0,       100,   NA,    NA,          NA,          NA,                  NA,
    1961L, "ESP-1800-2025", "Bovine Meat",        2731L,          120,         120,              0,       0,       120,   NA,    NA,          NA,          NA,                  NA,
    1950L, "ESP-1800-2025", "Sugar (Raw Equivalent)", 2542L,      NA,          200,              0,       0,       200,   NA,    NA,          NA,          NA,                  NA
  )

  res_leg <- whep:::.finalise_historical(
    wide_in,
    whep::items_full,
    backcast_method = "legacy"
  )
  res_ssm <- whep:::.finalise_historical(
    wide_in,
    whep::items_full,
    backcast_method = "ssm_proxy",
    include_uncertainty = TRUE
  )

  # Legacy blindly zero-filled Wheat 1950 seed; ssm_proxy omits it as missing.
  leg_w50_seed <- res_leg |>
    dplyr::filter(
      .data$year == 1950L,
      .data$item_cbs_code == 2511L,
      .data$element == "seed"
    )
  ssm_w50_seed <- res_ssm |>
    dplyr::filter(
      .data$year == 1950L,
      .data$item_cbs_code == 2511L,
      .data$element == "seed"
    )
  expect_equal(leg_w50_seed$value, 0)
  expect_equal(nrow(ssm_w50_seed), 0L)

  # Wheat 1961 seed (observed) is kept.
  ssm_w61_seed <- res_ssm |>
    dplyr::filter(
      .data$year == 1961L,
      .data$item_cbs_code == 2511L,
      .data$element == "seed"
    )
  expect_equal(ssm_w61_seed$value, 40)
  expect_equal(ssm_w61_seed$imputation_status, "observed")

  # Wheat feed (never positive in active balance) is classified structural_zero.
  ssm_w50_feed <- res_ssm |>
    dplyr::filter(
      .data$year == 1950L,
      .data$item_cbs_code == 2511L,
      .data$element == "feed"
    )
  expect_equal(ssm_w50_feed$value, 0)
  expect_equal(ssm_w50_feed$imputation_status, "structural_zero")
  expect_equal(ssm_w50_feed$value_sd_log, 0)

  # Bovine Meat seed & production NA are structural_zero.
  ssm_bm_seed <- res_ssm |>
    dplyr::filter(
      .data$year == 1950L,
      .data$item_cbs_code == 2731L,
      .data$element == "seed"
    )
  ssm_bm_prod <- res_ssm |>
    dplyr::filter(
      .data$year == 1950L,
      .data$item_cbs_code == 2731L,
      .data$element == "production"
    )
  expect_equal(ssm_bm_seed$value, 0)
  expect_equal(ssm_bm_seed$imputation_status, "structural_zero")
  expect_equal(ssm_bm_prod$value, 0)
  expect_equal(ssm_bm_prod$imputation_status, "structural_zero")

  # Processed Crop products ("Sugar (Raw Equivalent)") production NA stays omitted.
  ssm_sug_prod <- res_ssm |>
    dplyr::filter(
      .data$year == 1950L,
      .data$item_cbs_code == 2542L,
      .data$element == "production"
    )
  expect_equal(nrow(ssm_sug_prod), 0L)
})

test_that("unproxied series stay missing rather than zero-filled under ssm_proxy", {
  # ROW-1850-2025 with aggregate_proxy = "none" has no proxy in 1950-1960.
  df_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,     ~value,
    1961L, "ROW-1850-2025", "Straw",   2105L,          "other_uses", 120
  )
  empty_pa <- tibble::tibble(
    year = integer(0),
    polity_code = character(0),
    item_cbs = character(0),
    item_cbs_code = integer(0),
    area_ha = numeric(0)
  )
  gdp_pop <- tibble::tibble(
    year = 1958L:1961L,
    polity_code = "ESP-1800-2025",
    pop = seq(100, 130, by = 10)
  )
  land_wide <- tibble::tibble(
    year = 1958L:1961L,
    polity_code = "ESP-1800-2025",
    Cropland = 1,
    Pasture = 1,
    agriland = 2
  )

  res_leg <- suppressMessages(whep:::.fill_historical_destinies(
    df_in,
    empty_pa,
    gdp_pop,
    land_wide,
    whep::items_full,
    aggregate_proxy = "none",
    complete_years = 1958L:1961L,
    backcast_method = "legacy"
  ))
  res_ssm <- suppressMessages(whep:::.fill_historical_destinies(
    df_in,
    empty_pa,
    gdp_pop,
    land_wide,
    whep::items_full,
    aggregate_proxy = "none",
    complete_years = 1958L:1961L,
    backcast_method = "ssm_proxy"
  ))

  leg_ou <- res_leg |>
    dplyr::filter(.data$year < 1961L, .data$element == "other_uses")
  ssm_ou <- res_ssm |>
    dplyr::filter(.data$year < 1961L, .data$element == "other_uses")
  expect_equal(leg_ou$value, c(0, 0, 0))
  expect_equal(nrow(ssm_ou), 0L)
})

test_that("ssm_proxy safely handles partial GDPpc, feed agriland fallback, negatives, and empty frames", {
  # 1. Partial GDPpc falls back cleanly to pure pop without scale jumps.
  yrs <- 1955L:1961L
  frame_pg <- tibble::tibble(
    year = yrs,
    polity_code = "ESP-1800-2025",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    food = c(rep(NA_real_, 6L), 200),
    other_uses = NA_real_,
    feed = NA_real_,
    processing = NA_real_
  )
  gdp_partial <- tibble::tibble(
    year = yrs,
    polity_code = "ESP-1800-2025",
    pop = seq(100, 160, by = 10),
    GDPpc = c(NA_real_, NA_real_, NA_real_, 1000, 1100, 1200, 1300)
  )
  land_empty <- tibble::tibble(
    year = integer(0),
    polity_code = character(0),
    agriland = numeric(0)
  )
  res_pg <- whep:::.fill_with_proxies(
    frame_pg,
    gdp_partial,
    land_empty,
    backcast_method = "ssm_proxy"
  )
  expect_equal(res_pg$food, 200 * (gdp_partial$pop / 160), tolerance = 1e-6)

  # 2. Land-only polity: feed falls back cleanly to agriland.
  frame_land <- tibble::tibble(
    year = 1958L:1961L,
    polity_code = "ESP-1800-2025",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    food = NA_real_,
    other_uses = NA_real_,
    feed = c(NA_real_, NA_real_, NA_real_, 100),
    processing = NA_real_
  )
  gdp_empty <- tibble::tibble(
    year = integer(0),
    polity_code = character(0),
    pop = numeric(0)
  )
  land_only <- tibble::tibble(
    year = 1958L:1961L,
    polity_code = "ESP-1800-2025",
    agriland = c(50, 60, 80, 100)
  )
  res_land <- whep:::.fill_with_proxies(
    frame_land,
    gdp_empty,
    land_only,
    backcast_method = "ssm_proxy"
  )
  expect_equal(res_land$feed, c(50, 60, 80, 100), tolerance = 1e-6)

  # 3. Negative values (e.g. negative_supply = "report" or negative anchor) do not abort.
  frame_neg <- tibble::tibble(
    year = 1959L:1961L,
    polity_code = "USA-1959-2025",
    item_cbs = "Tobacco",
    item_cbs_code = 2671L,
    food = c(NA_real_, -10, 100),
    other_uses = c(-240, NA_real_, 80),
    feed = NA_real_,
    processing = NA_real_
  )
  gdp_usa <- tibble::tibble(
    year = 1959L:1961L,
    polity_code = "USA-1959-2025",
    pop = c(90, 95, 100)
  )
  res_neg <- expect_no_error(whep:::.fill_with_proxies(
    frame_neg,
    gdp_usa,
    land_empty,
    backcast_method = "ssm_proxy"
  ))
  expect_equal(res_neg$other_uses[1L], -240)
  expect_equal(res_neg$food[2L], -10)

  # 4. Empty 0-row frames return cleanly with expected schema.
  empty_w <- frame_pg[0L, ]
  res_emp_px <- whep:::.fill_with_proxies(
    empty_w,
    gdp_empty,
    land_empty,
    backcast_method = "ssm_proxy",
    include_uncertainty = TRUE
  )
  expect_equal(nrow(res_emp_px), 0L)
  expect_true("food_sd_log" %in% names(res_emp_px))

  res_emp_fin <- whep:::.finalise_historical(
    empty_w,
    whep::items_full,
    backcast_method = "ssm_proxy",
    include_uncertainty = TRUE
  )
  expect_equal(nrow(res_emp_fin), 0L)
  expect_true(all(
    c("element", "value", "imputation_status", "value_sd_log") %in%
      names(res_emp_fin)
  ))
})

test_that("offline synthetic 1961-1975 holdout with -30% anchor shock favors ssm_proxy", {
  # Synthetic multi-polity holdout mirroring the real FAOSTAT CBS benchmark:
  # mask 1961-1975, anchor 1976-1985, apply -30% single-year shock at 1976.
  yrs <- 1961L:1985L
  pols <- c("ESP-1800-2025", "FRA-1870-2025", "IND-1949-2025")
  pop_rates <- c(0.012, 0.008, 0.022)
  gdp_rates <- c(0.035, 0.030, 0.020)

  gdp_pop <- purrr::pmap(
    list(pols, pop_rates, gdp_rates),
    function(p, pr, gr) {
      tibble::tibble(
        year = yrs,
        polity_code = p,
        pop = 1000 * exp(pr * (yrs - 1961L)),
        GDPpc = 1500 * exp(gr * (yrs - 1961L))
      )
    }
  ) |>
    purrr::list_rbind()

  land_wide <- tibble::tibble(
    year = rep(yrs, times = length(pols)),
    polity_code = rep(pols, each = length(yrs)),
    agriland = 100 * exp(0.002 * (rep(yrs, times = length(pols)) - 1961L))
  )

  truth_tbl <- gdp_pop |>
    dplyr::mutate(
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      driver = .data$pop * (.data$GDPpc^0.25),
      food = 400 * .data$driver / 1000,
      feed = 120 * .data$driver / 1000,
      other_uses = 50 * .data$driver / 1000,
      processing = 80 * .data$driver / 1000
    )

  masked <- truth_tbl |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs",
      "item_cbs_code",
      "food",
      "feed",
      "other_uses",
      "processing"
    ) |>
    dplyr::mutate(
      dplyr::across(
        c("food", "feed", "other_uses", "processing"),
        \(x) {
          dplyr::case_when(
            .data$year <= 1975L ~ NA_real_,
            .data$year == 1976L ~ x * 0.70,
            TRUE ~ x
          )
        }
      )
    )

  leg <- whep:::.fill_with_proxies(
    masked,
    gdp_pop,
    land_wide,
    backcast_method = "legacy"
  )
  ssm <- whep:::.fill_with_proxies(
    masked,
    gdp_pop,
    land_wide,
    backcast_method = "ssm_proxy"
  )

  hold <- truth_tbl$year <= 1975L
  for (el in c("food", "feed", "other_uses", "processing")) {
    err_leg <- stats::median(abs(log(leg[[el]][hold] / truth_tbl[[el]][hold])))
    err_ssm <- stats::median(abs(log(ssm[[el]][hold] / truth_tbl[[el]][hold])))
    expect_lt(err_ssm, 0.03)
    expect_lt(err_ssm, err_leg * 0.15)
  }
})

test_that("ssm_proxy respects weak anchor flags and preserves legacy area_code parity", {
  fix <- .ssm_hist_fixture(shock_1961 = FALSE, with_gdppc = TRUE)

  # Apply a mild -12% dip at 1961 (below min_dev = 0.20 anomaly trigger) and
  # compare official/standardized flag "S" vs imputed weak flag "I" at 1961.
  cbs_s <- fix$cbs_raw0 |>
    dplyr::mutate(
      value = dplyr::if_else(
        .data$year == 1961L & .data$element == "food",
        .data$value * 0.88,
        .data$value
      )
    )
  cbs_i <- cbs_s |>
    dplyr::mutate(
      fao_flag = dplyr::if_else(
        .data$year == 1961L & .data$element == "food",
        "I",
        .data$fao_flag
      )
    )

  out_s <- suppressMessages(whep:::.cbs_extend_historical(
    cbs_s,
    fix$inputs,
    fix$years,
    backcast_method = "ssm_proxy"
  ))
  out_i <- suppressMessages(whep:::.cbs_extend_historical(
    cbs_i,
    fix$inputs,
    fix$years,
    backcast_method = "ssm_proxy"
  ))

  f60_true <- fix$truth$food[match(1960L, fix$years)]
  f60_s <- out_s$value[out_s$year == 1960L & out_s$element == "food"]
  f60_i <- out_i$value[out_i$year == 1960L & out_i$element == "food"]
  # Weak flag "I" on 1961 pulls 1960 closer to the clean 1962-1965 trajectory.
  expect_lt(abs(f60_i - f60_true), abs(f60_s - f60_true))

  # Legacy area_code input achieves numerical parity with native polity_code.
  cbs_leg <- fix$cbs_raw0 |>
    dplyr::mutate(area_code = 203L) |>
    dplyr::select(-"polity_code")
  inputs_leg <- list(
    primary_cbs_area = tibble::tibble(
      year = integer(0),
      area_code = integer(0),
      item_cbs = character(0),
      item_cbs_code = integer(0),
      area_ha = numeric(0)
    ),
    gdp_pop = fix$inputs$gdp_pop |>
      dplyr::mutate(area_code = "ESP") |>
      dplyr::select(-"polity_code"),
    land_areas_wide = fix$inputs$land_areas_wide |>
      dplyr::mutate(area_code = 203L) |>
      dplyr::select(-"polity_code")
  )

  res_pol <- suppressMessages(whep:::.cbs_extend_historical(
    fix$cbs_raw0,
    fix$inputs,
    fix$years,
    backcast_method = "ssm_proxy"
  ))
  res_leg <- suppressMessages(whep:::.cbs_extend_historical(
    cbs_leg,
    inputs_leg,
    fix$years,
    backcast_method = "ssm_proxy"
  ))
  expect_false("area_code" %in% names(res_pol))
  expect_false("polity_code" %in% names(res_leg))
  pol_ord <- dplyr::arrange(
    res_pol,
    .data$year,
    .data$item_cbs_code,
    .data$element
  )
  leg_ord <- dplyr::arrange(
    res_leg,
    .data$year,
    .data$item_cbs_code,
    .data$element
  )
  expect_equal(pol_ord$element, leg_ord$element)
  expect_equal(pol_ord$value, leg_ord$value, tolerance = 1e-12)
})

test_that(".cbs_extend_historical and share helpers keep DT immutability and carry access", {
  fix <- .ssm_hist_fixture()
  cbs_dt <- data.table::as.data.table(fix$cbs_raw0)
  snap <- serialize(cbs_dt, NULL)

  out_leg <- suppressMessages(whep:::.cbs_extend_historical(
    cbs_dt,
    fix$inputs,
    fix$years,
    backcast_method = "legacy",
    include_uncertainty = TRUE
  ))
  expect_identical(serialize(cbs_dt, NULL), snap)
  expect_true(all(
    c("imputation_status", "value_sd_log", "value_lower", "value_upper") %in%
      names(out_leg)
  ))

  cbs_r <- whep:::.mark_restricted_derived(data.table::copy(cbs_dt))
  out_r <- suppressMessages(whep:::.cbs_extend_historical(
    cbs_r,
    fix$inputs,
    fix$years,
    backcast_method = "ssm_proxy",
    include_uncertainty = TRUE
  ))
  expect_identical(whep::whep_data_access(out_r), "restricted")

  # .fill_share_columns & .apply_filled_shares must not mutate caller DT
  sh_dt <- data.table::data.table(
    year = c(1959L, 1960L, 1961L),
    polity_code = rep("ESP-1800-2025", 3L),
    item_cbs = rep("Wheat and products", 3L),
    item_cbs_code = rep(2511L, 3L),
    domestic_supply = c(100, 100, 100),
    production = c(100, 100, 100),
    area_ha = c(50, 50, 50),
    food = c(NA_real_, NA_real_, 60),
    feed = c(NA_real_, NA_real_, 20),
    other_uses = c(NA_real_, NA_real_, 10),
    processing = c(NA_real_, NA_real_, 5),
    processing_primary = c(NA_real_, NA_real_, 0),
    seed = c(NA_real_, NA_real_, 5),
    food_share = c(0.4, NA_real_, 0.6),
    feed_share = c(NA_real_, NA_real_, 0.2),
    other_uses_share = c(NA_real_, NA_real_, 0.1),
    processing_share = c(NA_real_, NA_real_, 0.05),
    processing_primary_share = c(NA_real_, NA_real_, 0),
    seed_rate = c(NA_real_, NA_real_, 0.1)
  )
  sh_snap <- serialize(sh_dt, NULL)
  filled_sh <- whep:::.fill_share_columns(sh_dt)
  expect_identical(serialize(sh_dt, NULL), sh_snap)
  expect_equal(filled_sh$food_share, c(0.4, 0.5, 0.6))

  app_snap <- serialize(filled_sh, NULL)
  applied <- whep:::.apply_filled_shares(filled_sh, "area_rate")
  expect_identical(serialize(filled_sh, NULL), app_snap)
  expect_equal(applied$food, c(40, 50, 60))
})
