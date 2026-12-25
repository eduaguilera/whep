.pre1961_fixture_primary <- function(years) {
  fao_years <- intersect(as.integer(years), c(1961L:1975L, 2007L:2013L))
  if (length(fao_years) == 0L) {
    return(tibble::tibble(
      year = integer(),
      area = character(),
      area_code = integer(),
      polity_code = character(),
      item_prod = character(),
      item_prod_code = character(),
      item_cbs = character(),
      item_cbs_code = integer(),
      live_anim = character(),
      live_anim_code = character(),
      unit = character(),
      value = numeric(),
      source = character(),
      fao_flag = character()
    ))
  }

  n <- length(fao_years)
  idx <- seq_len(n)
  pol <- "ESP-1800-2025"

  mk <- function(item, code, cbs, cbs_code, anim, anim_code, unit, vals) {
    tibble::tibble(
      year = fao_years,
      area = "Spain",
      area_code = 203L,
      polity_code = pol,
      item_prod = item,
      item_prod_code = code,
      item_cbs = cbs,
      item_cbs_code = cbs_code,
      live_anim = anim,
      live_anim_code = anim_code,
      unit = unit,
      value = vals,
      source = "FAOSTAT_prod",
      fao_flag = "A"
    )
  }

  wheat_ha <- 4000 + 30 * idx
  wheat_y <- 1.2 + 0.04 * idx
  barley_ha <- 1500 + 20 * idx
  barley_y <- 1.0 + 0.03 * idx
  cattle_h <- 3000 + 40 * idx
  cattle_lu <- 2400 + 32 * idx
  milk_t <- 2500 + 50 * idx

  dplyr::bind_rows(
    mk(
      "Wheat",
      "15",
      "Wheat and products",
      2511L,
      NA_character_,
      NA_character_,
      "ha",
      wheat_ha
    ),
    mk(
      "Wheat",
      "15",
      "Wheat and products",
      2511L,
      NA_character_,
      NA_character_,
      "tonnes",
      wheat_ha * wheat_y
    ),
    mk(
      "Wheat",
      "15",
      "Wheat and products",
      2511L,
      NA_character_,
      NA_character_,
      "t_ha",
      wheat_y
    ),
    mk(
      "Barley",
      "44",
      "Barley and products",
      2513L,
      NA_character_,
      NA_character_,
      "ha",
      barley_ha
    ),
    mk(
      "Barley",
      "44",
      "Barley and products",
      2513L,
      NA_character_,
      NA_character_,
      "tonnes",
      barley_ha * barley_y
    ),
    mk(
      "Barley",
      "44",
      "Barley and products",
      2513L,
      NA_character_,
      NA_character_,
      "t_ha",
      barley_y
    ),
    mk(
      "Cattle",
      "866",
      "Cattle",
      866L,
      "Cattle",
      "866",
      "heads",
      cattle_h
    ),
    mk(
      "Cattle",
      "866",
      "Cattle",
      866L,
      "Cattle",
      "866",
      "LU",
      cattle_lu
    ),
    mk(
      "Milk, whole fresh cow",
      "882",
      "Milk - Excluding Butter",
      2848L,
      "Cattle",
      "866",
      "tonnes",
      milk_t
    ),
    mk(
      "Milk, whole fresh cow",
      "882",
      "Milk - Excluding Butter",
      2848L,
      "Cattle",
      "866",
      "t_head",
      milk_t / cattle_h
    ),
    mk(
      "Milk, whole fresh cow",
      "882",
      "Milk - Excluding Butter",
      2848L,
      "Cattle",
      "866",
      "t_LU",
      milk_t / cattle_lu
    )
  )
}

.pre1961_fixture_land <- function(years) {
  yrs <- sort(unique(as.integer(years)))
  # Non-linear trajectory so skipping intermediate years changes proxy drift.
  phase <- (yrs - 1940) / 21
  crop_mha <- 10 + 2 * phase + 1.5 * sin(phase * pi)
  pastr_mha <- 8 + 1 * phase - 0.8 * sin(phase * pi)

  dplyr::bind_rows(
    tibble::tibble(
      year = yrs,
      iso3c = "ESP",
      area = "Spain",
      area_code = 203L,
      polity_code = "ESP-1800-2025",
      Land_Use = "c3ann",
      Area_Mha = crop_mha
    ),
    tibble::tibble(
      year = yrs,
      iso3c = "ESP",
      area = "Spain",
      area_code = 203L,
      polity_code = "ESP-1800-2025",
      Land_Use = "pastr",
      Area_Mha = pastr_mha
    )
  )
}

.pre1961_fixture_int_yields <- function(years) {
  empty <- tibble::tibble(
    year = integer(),
    area_code = integer(),
    polity_code = character(),
    item_prod_code = character(),
    yield = numeric()
  )
  yrs_all <- intersect(as.integer(years), 1940L:1961L)
  # Barley starts at 1945 so a 1940-only panel without 1941-1960 misses it
  # completely and silently falls back to pop^0.50 in ssm_proxy.
  yrs_barley <- intersect(as.integer(years), 1945L:1961L)

  wheat <- if (length(yrs_all) > 0L) {
    tibble::tibble(
      year = yrs_all,
      area_code = 203L,
      polity_code = "ESP-1800-2025",
      item_prod_code = "15",
      yield = 0.8 + 0.4 * ((yrs_all - 1940) / 21) + 0.15 * sin(yrs_all / 3)
    )
  } else {
    empty
  }

  barley <- if (length(yrs_barley) > 0L) {
    tibble::tibble(
      year = yrs_barley,
      area_code = 203L,
      polity_code = "ESP-1800-2025",
      item_prod_code = "44",
      yield = 0.55 + 0.45 * ((yrs_barley - 1945) / 16)
    )
  } else {
    empty
  }

  data.table::as.data.table(dplyr::bind_rows(wheat, barley))
}

.pre1961_fixture_pop <- function(years) {
  yrs <- sort(unique(as.integer(years)))
  phase <- (yrs - 1940) / 35
  tibble::tibble(
    year = yrs,
    area_code = 203L,
    polity_code = "ESP-1800-2025",
    pop = 25000 * exp(0.45 * phase + 0.08 * sin(phase * 2 * pi)),
    gdppc = 2000 * exp(0.8 * phase)
  )
}

.run_pre1961_build <- function(
  start_year,
  end_year,
  backcast_method = "legacy",
  historical_data = NULL,
  include_uncertainty = FALSE
) {
  testthat::local_mocked_bindings(
    .read_cbs_production = function(years = NULL, elements = NULL) {
      out <- data.table::data.table(year = integer(), area_code = integer())
      attr(out, ".cb_extracts") <- list()
      out
    },
    .read_fao_crop_liv = function(years = NULL) {
      tibble::tibble(
        year = intersect(as.integer(years), c(1961L:1975L, 2007L:2013L)),
        area = "Spain",
        area_code = 203L,
        polity_code = "ESP-1800-2025"
      )
    },
    .build_fodder = function(fao_crop_liv, years = NULL, ...) {
      fao_crop_liv[0L, ]
    },
    .build_livestock_stocks = function(fao_combined, years = NULL, ...) {
      fao_combined[0L, ]
    },
    .build_livestock_slaughter = function(fao_combined, ...) {
      tibble::tibble(
        year = integer(),
        area = character(),
        polity_code = character(),
        item_prod = character(),
        item_prod_code = character(),
        item_cbs = character(),
        item_cbs_code = integer(),
        live_anim = character(),
        live_anim_code = character(),
        unit = character(),
        value = numeric(),
        source = character(),
        fao_flag = character()
      )
    },
    .combine_primary_raw = function(fao_combined, fao_liv_all) fao_combined,
    .compute_yields = function(primary_raw, cbs_prod_raw, ...) primary_raw,
    .assemble_production_raw = function(yield_all, stocks = NULL, ...) {
      .pre1961_fixture_primary(unique(yield_all$year))
    },
    .read_land_areas = function(years = NULL, ...) {
      .pre1961_fixture_land(years)
    },
    .read_int_yields = function(years = NULL) {
      .pre1961_fixture_int_yields(years)
    },
    .read_backcast_covariates = function(years, ...) {
      .pre1961_fixture_pop(years)
    },
    .package = "whep"
  )

  suppressMessages(
    whep::build_primary_production(
      start_year = start_year,
      end_year = end_year,
      historical_data = historical_data,
      federation_land = "none",
      backcast_method = backcast_method,
      include_uncertainty = include_uncertainty
    )
  )
}

.sort_prod_rows <- function(df) {
  dplyr::arrange(
    df,
    .data$year,
    .data$polity_code,
    .data$item_prod_code,
    .data$item_cbs_code,
    .data$live_anim_code,
    .data$unit
  )
}

testthat::test_that("legacy build_primary_production(1940, 1940) matches 1940:1961 (#1655)", {
  single <- .run_pre1961_build(1940L, 1940L, backcast_method = "legacy") |>
    .sort_prod_rows()
  ref <- .run_pre1961_build(1940L, 1961L, backcast_method = "legacy") |>
    dplyr::filter(.data$year == 1940L) |>
    .sort_prod_rows()

  testthat::expect_equal(nrow(single), nrow(ref))
  testthat::expect_true(all(
    c("ha", "t_ha", "tonnes", "heads", "LU", "t_head", "t_LU") %in%
      unique(single$unit)
  ))
  testthat::expect_equal(single$unit, ref$unit)
  testthat::expect_equal(single$item_prod_code, ref$item_prod_code)
  testthat::expect_equal(single$source, ref$source)
  testthat::expect_equal(single$value, ref$value, tolerance = 0)
})

testthat::test_that("ssm_proxy build_primary_production(1940, 1940) matches 1940:1961 (#1655)", {
  single <- .run_pre1961_build(
    1940L,
    1940L,
    backcast_method = "ssm_proxy",
    include_uncertainty = TRUE
  ) |>
    .sort_prod_rows()
  ref <- .run_pre1961_build(
    1940L,
    1961L,
    backcast_method = "ssm_proxy",
    include_uncertainty = TRUE
  ) |>
    dplyr::filter(.data$year == 1940L) |>
    .sort_prod_rows()

  testthat::expect_equal(nrow(single), nrow(ref))
  testthat::expect_equal(single$unit, ref$unit)
  testthat::expect_equal(single$item_prod_code, ref$item_prod_code)
  testthat::expect_equal(single$source, ref$source)
  testthat::expect_equal(single$value, ref$value, tolerance = 0)
  testthat::expect_equal(single$value_sd_log, ref$value_sd_log, tolerance = 0)
})

testthat::test_that("pre-1961 multi-year window 1950:1955 matches 1950:1961 for both methods", {
  for (method in c("legacy", "ssm_proxy")) {
    win <- .run_pre1961_build(1950L, 1955L, backcast_method = method) |>
      .sort_prod_rows()
    ref <- .run_pre1961_build(1950L, 1961L, backcast_method = method) |>
      dplyr::filter(.data$year %in% 1950L:1955L) |>
      .sort_prod_rows()

    testthat::expect_equal(sort(unique(win$year)), 1950L:1955L)
    testthat::expect_equal(nrow(win), nrow(ref))
    testthat::expect_equal(win$unit, ref$unit)
    testthat::expect_equal(win$source, ref$source)
    testthat::expect_equal(win$value, ref$value, tolerance = 0)
  }
})

testthat::test_that("spanning window 1955:1962 matches 1955:1958 pre-1961 and keeps 1962", {
  for (method in c("legacy", "ssm_proxy")) {
    span <- .run_pre1961_build(1955L, 1962L, backcast_method = method) |>
      .sort_prod_rows()
    pre_only <- .run_pre1961_build(1955L, 1958L, backcast_method = method) |>
      .sort_prod_rows()

    testthat::expect_equal(sort(unique(span$year)), 1955L:1962L)
    span_sub <- dplyr::filter(span, .data$year %in% 1955L:1958L)
    testthat::expect_equal(nrow(pre_only), nrow(span_sub))
    testthat::expect_equal(pre_only$value, span_sub$value, tolerance = 0)
    testthat::expect_equal(pre_only$source, span_sub$source)
  }
})

testthat::test_that("post-1961 window 2010:2010 stays scoped and matches 2009:2011", {
  for (method in c("legacy", "ssm_proxy")) {
    single <- .run_pre1961_build(2010L, 2010L, backcast_method = method) |>
      .sort_prod_rows()
    wider <- .run_pre1961_build(2009L, 2011L, backcast_method = method) |>
      dplyr::filter(.data$year == 2010L) |>
      .sort_prod_rows()

    testthat::expect_equal(unique(single$year), 2010L)
    testthat::expect_equal(nrow(single), nrow(wider))
    testthat::expect_equal(single$value, wider$value, tolerance = 0)
    testthat::expect_equal(single$source, wider$source)
  }
})

testthat::test_that("pre-1961 window preserves intermediate historical_data anchors before 1961", {
  hist_anchor <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit,    ~value, ~source,
    1950L, 203L,       "15",            "ha",     9000,   "census",
    1950L, 203L,       "15",            "tonnes", 18000,  "census"
  )

  single <- .run_pre1961_build(
    1940L,
    1940L,
    backcast_method = "legacy",
    historical_data = hist_anchor
  ) |>
    .sort_prod_rows()
  ref <- .run_pre1961_build(
    1940L,
    1961L,
    backcast_method = "legacy",
    historical_data = hist_anchor
  ) |>
    dplyr::filter(.data$year == 1940L) |>
    .sort_prod_rows()

  testthat::expect_equal(nrow(single), nrow(ref))
  testthat::expect_equal(single$source, ref$source)
  testthat::expect_equal(single$value, ref$value, tolerance = 0)
  wheat_ha <- dplyr::filter(
    single,
    .data$item_prod_code == 15,
    .data$unit == "ha"
  )
  testthat::expect_equal(wheat_ha$source, "historical_LUH2_cropland")
})

testthat::test_that(".extend_historical bridges non-contiguous pre-1961 years_df to 1961", {
  primary <- .pre1961_fixture_primary(1961L) |>
    dplyr::filter(.data$item_prod_code == "15", .data$unit == "ha")
  land <- .pre1961_fixture_land(1955L:1961L)

  sparse <- suppressMessages(whep:::.extend_historical(
    primary,
    years_df = tibble::tibble(year = c(1955L, 1958L)),
    land_areas = land,
    backcast_method = "legacy"
  )) |>
    dplyr::filter(.data$year %in% c(1955L, 1958L)) |>
    dplyr::arrange(.data$year)

  full <- suppressMessages(whep:::.extend_historical(
    primary,
    years_df = tibble::tibble(year = 1955L:1961L),
    land_areas = land,
    backcast_method = "legacy"
  )) |>
    dplyr::filter(.data$year %in% c(1955L, 1958L)) |>
    dplyr::arrange(.data$year)

  testthat::expect_false(anyNA(sparse$value))
  testthat::expect_equal(sparse$value, full$value, tolerance = 0)
  testthat::expect_equal(sparse$source, full$source)
})
