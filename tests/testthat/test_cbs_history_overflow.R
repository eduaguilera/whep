# Regression and diagnostic tests for historical destiny share overflow
# (whep#980):
# 1. `share_overflow = "drop"` must not let `.fill_with_proxies()` back-cast
#    from the violating observation whose share was just dropped.
# 2. Structural `processing_primary` construction rows (`.cbs_pp_items()`)
#    are trade ratios, not balance violations: `"clamp"`/`"drop"` must not
#    mutate them and `"abort"` must only abort on non-structural violations.
# 3. `.summarize_share_overflow()` provides a typed per-(destiny, structural)
#    diagnostic summary without moving published values.

.overflow_polity_args <- function(with_proxies = TRUE) {
  if (!isTRUE(with_proxies)) {
    return(list(
      primary_area = tibble::tibble(
        year = integer(),
        polity_code = character(),
        item_cbs = character(),
        item_cbs_code = integer(),
        area_ha = double()
      ),
      gdp_pop = tibble::tibble(
        year = integer(),
        polity_code = character(),
        pop = double()
      ),
      land_wide = tibble::tibble(
        year = integer(),
        polity_code = character(),
        Cropland = double(),
        Pasture = double(),
        agriland = double()
      )
    ))
  }
  list(
    primary_area = tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_cbs = character(),
      item_cbs_code = integer(),
      area_ha = double()
    ),
    gdp_pop = tibble::tribble(
      ~year, ~polity_code,    ~pop,
      1950L, "KWT-1800-2025", 900,
      1951L, "KWT-1800-2025", 1000,
      1952L, "KWT-1800-2025", 1100,
      1950L, "FRA-1919-2025", 41800,
      1951L, "FRA-1919-2025", 46000
    ),
    land_wide = tibble::tribble(
      ~year, ~polity_code,    ~Cropland, ~Pasture, ~agriland,
      1950L, "KWT-1800-2025", 10,        10,       20,
      1951L, "KWT-1800-2025", 12,        12,       24,
      1952L, "KWT-1800-2025", 14,        14,       28,
      1950L, "FRA-1919-2025", 100,       100,      200,
      1951L, "FRA-1919-2025", 100,       100,      200
    )
  )
}

test_that("share_overflow = 'drop' is not bypassed by proxy backcasting", {
  # Real builds always supply non-empty `gdp_pop` and `land_wide`. Before this
  # fix, `share_overflow = "drop"` cleared `other_uses_share` to NA, leaving
  # 1950 NA after `.apply_filled_shares()`, and `.fill_with_proxies()` then
  # back-cast the violating 1951 observation (`1373`) via `pop` -- even on a
  # zero-supply year -- producing higher pre-1961 values than `"report"`.
  df <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,            ~item_cbs_code, ~element,          ~value,
    1950L, "KWT-1800-2025", "Hides and skins",    2748L,          "production",      100,
    1950L, "KWT-1800-2025", "Hides and skins",    2748L,          "import",          20,
    1950L, "KWT-1800-2025", "Hides and skins",    2748L,          "export",          0,
    1951L, "KWT-1800-2025", "Hides and skins",    2748L,          "domestic_supply", 123,
    1951L, "KWT-1800-2025", "Hides and skins",    2748L,          "other_uses",      1373,
    1950L, "FRA-1919-2025", "Soft-Fibres, Other", 2664L,          "production",      10,
    1950L, "FRA-1919-2025", "Soft-Fibres, Other", 2664L,          "import",          0,
    1950L, "FRA-1919-2025", "Soft-Fibres, Other", 2664L,          "export",          50,
    1951L, "FRA-1919-2025", "Soft-Fibres, Other", 2664L,          "domestic_supply", 12050,
    1951L, "FRA-1919-2025", "Soft-Fibres, Other", 2664L,          "other_uses",      65573
  )
  a <- .overflow_polity_args(with_proxies = TRUE)

  res <- suppressWarnings(suppressMessages(
    whep:::.fill_historical_destinies(
      df,
      a$primary_area,
      a$gdp_pop,
      a$land_wide,
      whep::items_full,
      share_overflow = "drop",
      negative_supply = "floor"
    )
  ))

  kwt_50 <- res |>
    dplyr::filter(
      .data$polity_code == "KWT-1800-2025",
      .data$year == 1950L,
      .data$element == "other_uses"
    ) |>
    dplyr::pull(.data$value)
  kwt_51 <- res |>
    dplyr::filter(
      .data$polity_code == "KWT-1800-2025",
      .data$year == 1951L,
      .data$element == "other_uses"
    ) |>
    dplyr::pull(.data$value)
  fra_50 <- res |>
    dplyr::filter(
      .data$polity_code == "FRA-1919-2025",
      .data$year == 1950L,
      .data$element == "other_uses"
    ) |>
    dplyr::pull(.data$value)
  fra_51 <- res |>
    dplyr::filter(
      .data$polity_code == "FRA-1919-2025",
      .data$year == 1951L,
      .data$element == "other_uses"
    ) |>
    dplyr::pull(.data$value)

  expect_equal(kwt_50, 0)
  expect_equal(kwt_51, 1373)
  expect_equal(fra_50, 0)
  expect_equal(fra_51, 65573)
})

test_that("share_overflow = 'drop' still fills from a valid neighbour with proxies", {
  # 1951 is a balanced observation (feed_share = 0.5) while 1952 violates
  # (feed_share = 2.5). 1950 has no supply so it relies on `.fill_with_proxies()`
  # via `agriland`: `"drop"` must anchor on 1951 (50 * 20/24), not 1952, while
  # keeping 1952's observed value untouched.
  df <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,               ~item_cbs_code, ~element,          ~value,
    1950L, "KWT-1800-2025", "Oilseed Cakes, Other",  2598L,          "production",      100,
    1951L, "KWT-1800-2025", "Oilseed Cakes, Other",  2598L,          "domestic_supply", 100,
    1951L, "KWT-1800-2025", "Oilseed Cakes, Other",  2598L,          "feed",            50,
    1952L, "KWT-1800-2025", "Oilseed Cakes, Other",  2598L,          "domestic_supply", 100,
    1952L, "KWT-1800-2025", "Oilseed Cakes, Other",  2598L,          "feed",            250
  )
  a <- .overflow_polity_args(with_proxies = TRUE)

  res <- suppressWarnings(suppressMessages(
    whep:::.fill_historical_destinies(
      df,
      a$primary_area,
      a$gdp_pop,
      a$land_wide,
      whep::items_full,
      share_overflow = "drop"
    )
  ))

  feed_50 <- res |>
    dplyr::filter(.data$year == 1950L, .data$element == "feed") |>
    dplyr::pull(.data$value)
  feed_52 <- res |>
    dplyr::filter(.data$year == 1952L, .data$element == "feed") |>
    dplyr::pull(.data$value)

  expect_equal(feed_50, 50 * 20 / 24, tolerance = 1e-10)
  expect_equal(feed_52, 250)
})

test_that("share_overflow = 'drop' also blocks ssm_proxy from back-casting a dropped anchor", {
  df <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,         ~item_cbs_code, ~element,          ~value,
    1950L, "KWT-1800-2025", "Hides and skins", 2748L,          "production",      100,
    1950L, "KWT-1800-2025", "Hides and skins", 2748L,          "import",          20,
    1950L, "KWT-1800-2025", "Hides and skins", 2748L,          "export",          0,
    1951L, "KWT-1800-2025", "Hides and skins", 2748L,          "domestic_supply", 123,
    1951L, "KWT-1800-2025", "Hides and skins", 2748L,          "other_uses",      1373
  )
  a <- .overflow_polity_args(with_proxies = TRUE)

  res <- suppressWarnings(suppressMessages(
    whep:::.fill_historical_destinies(
      df,
      a$primary_area,
      a$gdp_pop,
      a$land_wide,
      whep::items_full,
      share_overflow = "drop",
      backcast_method = "ssm_proxy",
      include_uncertainty = TRUE
    )
  ))

  row_50 <- res |>
    dplyr::filter(.data$year == 1950L, .data$element == "other_uses")
  row_51 <- res |>
    dplyr::filter(.data$year == 1951L, .data$element == "other_uses")

  expect_equal(nrow(row_50), 0L)
  expect_equal(row_51$value, 1373)
  expect_true(is.na(row_51$value_sd_log))
})

test_that("structural processing_primary overflow is unaffected by clamp/drop and does not abort", {
  # Hops is in `.cbs_pp_items()`: its `processing_primary` is a copy of
  # production, so `processing_primary / domestic_supply > 1` in net-exporting
  # years is a trade ratio, not a balance violation. No `share_overflow` setting
  # may mutate it, and `share_overflow = "abort"` must warn rather than abort
  # when all overflow rows are structural.
  pp_only <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs, ~item_cbs_code, ~element,             ~value,
    1950L, "FRA-1919-2025", "Hops",    677L,           "production",         100,
    1950L, "FRA-1919-2025", "Hops",    677L,           "import",             0,
    1950L, "FRA-1919-2025", "Hops",    677L,           "export",             0,
    1951L, "FRA-1919-2025", "Hops",    677L,           "production",         1417,
    1951L, "FRA-1919-2025", "Hops",    677L,           "import",             0,
    1951L, "FRA-1919-2025", "Hops",    677L,           "export",             1000,
    1951L, "FRA-1919-2025", "Hops",    677L,           "processing_primary", 1417
  )
  a <- .overflow_polity_args(with_proxies = FALSE)

  run_pp <- function(method) {
    whep:::.fill_historical_destinies(
      pp_only,
      a$primary_area,
      a$gdp_pop,
      a$land_wide,
      whep::items_full,
      share_overflow = method
    )
  }

  r_rep <- suppressWarnings(suppressMessages(run_pp("report")))
  r_clm <- suppressWarnings(suppressMessages(run_pp("clamp")))
  r_drp <- suppressWarnings(suppressMessages(run_pp("drop")))

  pp_val <- function(x) {
    x |>
      dplyr::filter(
        .data$year == 1950L,
        .data$element == "processing_primary"
      ) |>
      dplyr::pull(.data$value)
  }
  expect_equal(pp_val(r_clm), pp_val(r_rep))
  expect_equal(pp_val(r_drp), pp_val(r_rep))

  expect_warning(
    r_abt <- suppressMessages(run_pp("abort")),
    class = "whep_destiny_share_overflow"
  )
  expect_equal(pp_val(r_abt), pp_val(r_rep))

  # Adding a genuine non-structural overflow MUST still cause `"abort"` to abort.
  mixed <- dplyr::bind_rows(
    pp_only,
    tibble::tribble(
      ~year, ~polity_code,    ~item_cbs,         ~item_cbs_code, ~element,          ~value,
      1951L, "KWT-1800-2025", "Hides and skins", 2748L,          "domestic_supply", 123,
      1951L, "KWT-1800-2025", "Hides and skins", 2748L,          "other_uses",      1373
    )
  )
  expect_error(
    suppressMessages(whep:::.fill_historical_destinies(
      mixed,
      a$primary_area,
      a$gdp_pop,
      a$land_wide,
      whep::items_full,
      share_overflow = "abort"
    )),
    class = "whep_destiny_share_overflow"
  )
})

test_that(".summarize_share_overflow returns per-(destiny, structural) diagnostics", {
  wide <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,            ~item_cbs_code, ~domestic_supply, ~food, ~feed, ~other_uses, ~processing, ~processing_primary,
    1961L, "KWT-1800-2025", "Hides and skins",    2748L,          123,              NA,    NA,    1373,        NA,          NA,
    1961L, "FRA-1919-2025", "Soft-Fibres, Other", 2664L,          12050,            NA,    NA,    65573,       NA,          NA,
    1961L, "ATG-1800-2025", "Sugar (Raw Equivalent)", 2542L,      2000,             23000, NA,    NA,          NA,          NA,
    1952L, "FRA-1919-2025", "Hops",               677L,           417,              NA,    NA,    NA,          NA,          1417,
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,          1000,             600,   200,   NA,          NA,          NA
  ) |>
    dplyr::mutate(
      food_share = whep:::.cbs_safe_ratio(.data$food, .data$domestic_supply),
      feed_share = whep:::.cbs_safe_ratio(.data$feed, .data$domestic_supply),
      other_uses_share = whep:::.cbs_safe_ratio(
        .data$other_uses,
        .data$domestic_supply
      ),
      processing_share = whep:::.cbs_safe_ratio(
        .data$processing,
        .data$domestic_supply
      ),
      processing_primary_share = whep:::.cbs_safe_ratio(
        .data$processing_primary,
        .data$domestic_supply
      )
    )

  s_wide <- whep:::.summarize_share_overflow(wide)
  s_over <- whep:::.summarize_share_overflow(
    whep:::.destiny_shares_above_one(wide)
  )
  expect_identical(s_wide, s_over)

  expect_equal(nrow(s_wide), 3L)
  # Non-structural rows come first, sorted by descending count.
  expect_equal(s_wide$structural, c(FALSE, FALSE, TRUE))
  expect_equal(s_wide$destiny, c("other_uses", "food", "processing_primary"))
  expect_equal(s_wide$n_rows, c(2L, 1L, 1L))
  expect_equal(
    s_wide$excess_tonnes,
    c((1373 - 123) + (65573 - 12050), 23000 - 2000, 1417 - 417)
  )
  expect_true(all(s_wide$excess_tonnes > 0))
  expect_true(all(s_wide$max_share >= s_wide$median_share))
  expect_true(all(s_wide$median_share > 1))

  # Balanced frame yields a typed 0-row summary.
  balanced <- wide[5L, ]
  s_empty <- whep:::.summarize_share_overflow(balanced)
  expect_equal(nrow(s_empty), 0L)
  expect_named(
    s_empty,
    c(
      "destiny",
      "structural",
      "n_rows",
      "total_value",
      "total_supply",
      "excess_tonnes",
      "median_share",
      "max_share"
    )
  )
})
