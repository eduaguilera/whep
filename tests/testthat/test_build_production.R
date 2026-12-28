# test_build_production.R — unit tests for R/build_production.R helpers

# -- Fixtures ------------------------------------------------------------------

.make_afse_stub <- function() {
  list(
    items_full = tibble::tribble(
      ~item_cbs, ~item_cbs_code, ~comm_group, ~group, ~default_destiny,
      "Wheat", 2511L, "Cereals", "Crop products", "Food",
      "Maize", 2514L, "Cereals", "Crop products", "Feed"
    ),
    items_prod_full = tibble::tribble(
      ~item_prod, ~item_prod_code, ~item_cbs, ~item_cbs_code, ~live_anim, ~live_anim_code,
      "Wheat", 15L, "Wheat", 2511L, NA_character_, NA_integer_,
      "Maize", 56L, "Maize", 2514L, NA_character_, NA_integer_
    ),
    regions_full = tibble::tribble(
      ~polity_name, ~polity_code, ~iso3c,
      "Spain", 203L, "ESP",
      "France", 68L, "FRA"
    ),
    polities_cats = tibble::tribble(
      ~polity_name, ~polity_code, ~dissolved,
      "Spain", 203L, FALSE,
      "France", 68L, FALSE
    ),
    Primary_double = tibble::tibble(
      Item_area = character(),
      multi_type = character()
    ),
    NoDataProducts = character()
  )
}

.make_primary_raw <- function() {
  tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~item_cbs, ~item_cbs_code, ~unit, ~value,
    2000L, "Spain", 203L, "Wheat", 15L, "Wheat", 2511L, "tonnes", 5000,
    2000L, "Spain", 203L, "Wheat", 15L, "Wheat", 2511L, "ha", 200,
    2001L, "Spain", 203L, "Wheat", 15L, "Wheat", 2511L, "tonnes", 5500,
    2001L, "Spain", 203L, "Wheat", 15L, "Wheat", 2511L, "ha", 210
  )
}


# -- filter_dissolved_countries ------------------------------------------------

test_that(".filter_dissolved_countries removes dissolved polities", {
  # `area` is periodized after `.aggregate_to_polities()`; the filter must
  # key on `area_code` (Czechoslovakia = 51), not on the plain name.
  df <- tibble::tribble(
    ~year, ~area, ~area_code, ~value,
    2000L, "Spain", 203L, 10,
    2000L, "Czechoslovakia (1947-1993)", 51L, 20,
    1990L, "Czechoslovakia (1947-1993)", 51L, 30
  )

  result <- whep:::.filter_dissolved_countries(df)
  # Czechoslovakia after 1992 should be removed
  expect_false(
    any(result$area_code == 51L & result$year > 1992)
  )
  # Czechoslovakia before 1993 should be kept
  expect_true(
    any(result$area_code == 51L & result$year == 1990)
  )
})

test_that(".filter_dissolved_countries dedups at the 1992/1993 boundary", {
  # Both the dissolved polity and its successors present in the overlap
  # years. Czechoslovakia (51) must go for 1993, successors for 1992.
  df <- tibble::tribble(
    ~year, ~area, ~area_code, ~value,
    1993L, "Czechoslovakia (1947-1993)", 51L, 20,
    1993L, "Czechia", 167L, 10,
    1993L, "Slovakia", 199L, 11,
    1992L, "Czechia", 167L, 9,
    1992L, "Slovakia", 199L, 8
  )

  result <- whep:::.filter_dissolved_countries(df)
  # dissolved parent removed after 1992
  expect_false(any(result$area_code == 51L))
  # successors removed before 1993
  expect_false(any(result$area_code %in% c(167L, 199L) & result$year < 1993))
  # successors kept in 1993
  expect_true(any(result$area_code == 167L & result$year == 1993))
  expect_true(any(result$area_code == 199L & result$year == 1993))
})


# -- drop_unreported_stock_tail (whep#1404, whep#1562) ------------------------

.sudan_stock_rows <- function() {
  tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~value,
    2011L, "Sudan (former)", 206L, "Cattle", 100,
    2012L, "Sudan (former)", 206L, "Cattle", 100,
    2015L, "Sudan (former)", 206L, "Cattle", 100,
    2012L, "Sudan", 276L, "Cattle", 70,
    2012L, "South Sudan", 277L, "Cattle", 30,
    2012L, "Ethiopia", 238L, "Cattle", 50
  )
}

# FAOSTAT reports the four French overseas departments until 2006; from 2007
# France (68) reports their herds inside its own (whep#1562).
.overseas_stock_rows <- function() {
  tibble::tribble(
    ~year, ~area, ~area_code, ~item_cbs, ~value,
    2006L, "Guadeloupe", 87L, "Cattle", 80,
    2007L, "Guadeloupe", 87L, "Cattle", 80,
    2023L, "Guadeloupe", 87L, "Cattle", 80,
    2006L, "Réunion", 182L, "Chickens", 15000,
    2010L, "Réunion", 182L, "Chickens", 15000,
    2010L, "French Guiana", 69L, "Pigs", 10,
    2010L, "Martinique", 135L, "Pigs", 20,
    2010L, "France", 68L, "Cattle", 19000
  )
}

test_that("stock rows stop at the area's last reported year (whep#1562)", {
  # The completion in `.combine_livestock()` carried the departments' 2006
  # herds flat to 2023 beside the France herd that already includes them.
  result <- suppressMessages(
    whep:::.drop_unreported_stock_tail(.overseas_stock_rows())
  )

  overseas <- c(69L, 87L, 135L, 182L)
  expect_false(any(result$area_code %in% overseas & result$year > 2006L))
  expect_equal(
    sort(result$area_code[result$year == 2006L]),
    c(87L, 182L)
  )
  # France is reported throughout and keeps its row.
  expect_true(any(result$area_code == 68L & result$year == 2010L))
})

test_that("the dropped stock tail is named, not silent", {
  expect_message(
    whep:::.drop_unreported_stock_tail(.overseas_stock_rows()),
    "Guadeloupe"
  )
  df <- dplyr::filter(.overseas_stock_rows(), year <= 2006L | area_code == 68L)
  expect_no_message(whep:::.drop_unreported_stock_tail(df))
  expect_equal(whep:::.drop_unreported_stock_tail(df), df)
  # A tail of completion zeros goes without a message: it carried no herd.
  zeros <- tibble::tribble(
    ~year, ~area_code, ~value,
    1992L, 51L, 5,
    1993L, 51L, 0
  )
  expect_no_message(result <- whep:::.drop_unreported_stock_tail(zeros))
  expect_equal(result$year, 1992L)
})

test_that("years past the area vocabulary's horizon are not a dropped tail", {
  # The stock pin runs past the last year the area vocabulary knows. No area
  # is reported then, so that is the vocabulary's horizon, not a retirement.
  df <- tibble::tribble(
    ~year, ~area_code, ~value,
    2023L, 68L, 1,
    2030L, 68L, 1,
    2030L, 87L, 1
  )
  result <- suppressMessages(whep:::.drop_unreported_stock_tail(df))
  expect_equal(result$area_code, c(68L, 68L))
  expect_true(any(result$year == 2030L))
})

test_that("the un-fold drops bucket 206's stock rows after it retires", {
  # Under the un-fold, 276/277 no longer sum into 206, so a 206 stock row after
  # 2011 (FAOSTAT's last year for the area) can only be the completion carrying
  # 206's last herd forward beside the successors reporting the same animals.
  skip_if_not_installed("withr")
  withr::local_options(whep.unfold_predecessor_bucket = "all")
  result <- suppressMessages(suppressWarnings(
    whep:::.drop_unreported_stock_tail(.sudan_stock_rows())
  ))

  expect_false(any(result$area_code == 206L & result$year > 2011L))
  expect_true(any(result$area_code == 206L & result$year == 2011L))
  expect_setequal(
    result$area_code[result$year == 2012L],
    c(276L, 277L, 238L)
  )
  # Heads in the region now equal what the successors report, as under the fold.
  sudan_2012 <- result$year == 2012L & result$area_code != 238L
  expect_equal(sum(result$value[sudan_2012]), 100)
})

test_that(".build_livestock_stocks applies the drop after the completion", {
  local_mocked_bindings(
    .read_livestock_stocks = function(years = NULL) NULL,
    .combine_livestock = function(...) .overseas_stock_rows(),
    .finalise_livestock = function(fao_liv_raw, ...) fao_liv_raw
  )
  result <- suppressMessages(whep:::.build_livestock_stocks(NULL))
  expect_false(any(result$area_code == 87L & result$year > 2006L))
  expect_true(any(result$area_code == 68L))
})

# -- add_historical_yields (pre-1962 yield proxy) ------------------------------

test_that(".add_historical_yields back-casts a periodized-name country", {
  # China's periodized `area` ("China (PRC)") never equals the plain proxy
  # name, so the proxy must join by `area_code` (41). If it matches, the
  # pre-1961 tonnes are back-cast from the yield-growth proxy.
  df <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~item_cbs, ~item_cbs_code, ~land_use, ~live_anim, ~live_anim_code, ~unit, ~value, ~source,
    1961L, "China (PRC)", 41L, "Wheat", "15", "Wheat", 2511L, "cropland", NA_character_, NA_integer_, "tonnes", 6000, "FAOSTAT_prod",
    1961L, "China (PRC)", 41L, "Wheat", "15", "Wheat", 2511L, "cropland", NA_character_, NA_integer_, "ha", 100, "FAOSTAT_prod",
    1960L, "China (PRC)", 41L, "Wheat", "15", "Wheat", 2511L, "cropland", NA_character_, NA_integer_, "tonnes", 0, "FAOSTAT_prod",
    1960L, "China (PRC)", 41L, "Wheat", "15", "Wheat", 2511L, "cropland", NA_character_, NA_integer_, "ha", 100, "FAOSTAT_prod"
  )
  int_yields <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~yield,
    1960L, 41L, "15", 2.0,
    1961L, 41L, "15", 2.5
  )

  result <- whep:::.add_historical_yields(df, int_yields) |>
    tibble::as_tibble()
  # proxy joined by code → yield attached for the periodized-name country
  expect_true(all(!is.na(result$yield)))
  # 1960 tonnes back-cast from proxy: 100 * (60 * 2.0/2.5) = 4800
  tonnes_1960 <- result$tonnes[result$year == 1960L]
  expect_equal(tonnes_1960, 4800)
})

# -- international-yields spikes (whep#1652) ----------------------------------

# A pin-shaped `international-yields` table: Turkiye wheat (223) with the
# pin's single 1940 value of 30.38 t/ha among ~0.8, India wheat (100) with its
# 1905-1909 run of 6.2-12.1 t/ha among ~1, and an olive-like series (260) with
# a genuine 2.4x swing that must survive. The reader mock honours `years` the
# way `.read_input()` does, so a scoped read sees only its own window.
.int_yields_spike_pin <- function() {
  turkiye <- tibble::tibble(
    year = 1930:1966,
    item_code = 15,
    area_code = 223,
    yield = 0.78 + 0.02 * sin(seq_along(1930:1966))
  ) |>
    dplyr::mutate(yield = dplyr::if_else(year == 1940, 30.38, yield))
  india <- tibble::tibble(
    year = 1895:1920,
    item_code = 15,
    area_code = 100,
    yield = 1 + 0.1 * cos(seq_along(1895:1920))
  ) |>
    dplyr::mutate(
      yield = dplyr::case_when(
        year == 1905 ~ 6.22,
        year == 1906 ~ 11.68,
        year == 1907 ~ 7.60,
        year == 1908 ~ 12.09,
        year == 1909 ~ 6.54,
        .default = yield
      )
    )
  olives <- tibble::tibble(
    year = 1930:1966,
    item_code = 260,
    area_code = 223,
    yield = rep(c(0.5, 1.2), length.out = 37)
  )
  data.table::as.data.table(dplyr::bind_rows(turkiye, india, olives))
}

.mock_int_yields_pin <- function(pin) {
  function(pin_alias, years = NULL, year_col = NULL) {
    if (is.null(years)) {
      return(data.table::copy(pin))
    }
    pin[year >= min(years) & year <= max(years)]
  }
}

test_that(".read_int_yields replaces isolated yield spikes (whep#1652)", {
  pin <- .int_yields_spike_pin()
  testthat::local_mocked_bindings(.read_input = .mock_int_yields_pin(pin))

  result <- suppressMessages(whep:::.read_int_yields()) |>
    tibble::as_tibble()
  yield_at <- function(code, item, yr) {
    result |>
      dplyr::filter(
        .data$area_code == code,
        .data$item_prod_code == item,
        .data$year == yr
      ) |>
      dplyr::pull(yield)
  }

  # The spikes sit at their own series' level, not 6-40x above it.
  expect_lt(yield_at(223L, "15", 1940), 1)
  expect_true(all(
    purrr::map_dbl(1905:1909, \(y) yield_at(100L, "15", y)) < 1.5
  ))
  # A yield that is not a spike passes through untouched.
  expect_equal(
    yield_at(223L, "15", 1939),
    pin[area_code == 223 & item_code == 15 & year == 1939, yield]
  )
  olives_out <- result |>
    dplyr::filter(.data$item_prod_code == "260") |>
    dplyr::arrange(.data$year) |>
    dplyr::pull(yield)
  olives_in <- pin[item_code == 260 & year < 1962][order(year), yield]
  expect_equal(olives_out, olives_in)
})

test_that("no international yield exceeds its spike bound (whep#1652)", {
  pin <- .int_yields_spike_pin()
  testthat::local_mocked_bindings(.read_input = .mock_int_yields_pin(pin))

  result <- suppressMessages(whep:::.read_int_yields())
  # The invariant over the whole output, independent of which rows were bad:
  # every yield is within the bound of its own series' centred window median.
  windows <- whep:::.int_yield_window_median(result)
  expect_true(all(
    result$yield <= whep:::.int_yield_spike_ratio * windows + 1e-12
  ))
})

test_that("a scoped international-yields read damps as a full one (#1652)", {
  pin <- .int_yields_spike_pin()
  testthat::local_mocked_bindings(.read_input = .mock_int_yields_pin(pin))

  full <- suppressMessages(whep:::.read_int_yields())
  scoped <- suppressMessages(whep:::.read_int_yields(years = 1940:1965))

  expect_equal(range(scoped$year), c(1940, 1961))
  key <- c("year", "area_code", "item_prod_code")
  expected <- full[year >= 1940][order(year, area_code, item_prod_code)]
  observed <- scoped[order(year, area_code, item_prod_code)]
  expect_equal(observed[, ..key], expected[, ..key])
  expect_equal(observed$yield, expected$yield)
  expect_equal(observed$yield_spike_replaced, expected$yield_spike_replaced)
})

test_that(".read_int_yields flags replaced rows and leaves clean rows FALSE (#1669)", {
  pin <- .int_yields_spike_pin()
  testthat::local_mocked_bindings(.read_input = .mock_int_yields_pin(pin))

  result <- suppressMessages(whep:::.read_int_yields()) |>
    tibble::as_tibble()

  expect_true("yield_spike_replaced" %in% names(result))
  expect_type(result$yield_spike_replaced, "logical")
  expect_false(anyNA(result$yield_spike_replaced))

  flagged <- result |>
    dplyr::filter(.data$yield_spike_replaced) |>
    dplyr::arrange(.data$area_code, .data$item_prod_code, .data$year)
  expect_equal(nrow(flagged), 6L)
  expect_equal(flagged$area_code, c(rep(100L, 5L), 223L))
  expect_equal(flagged$item_prod_code, rep("15", 6L))
  expect_equal(flagged$year, c(1905:1909, 1940L))

  olives <- result |>
    dplyr::filter(.data$item_prod_code == "260")
  expect_true(all(!olives$yield_spike_replaced))
})

test_that(".damp_int_yield_spikes handles zero spikes, all spikes, and empty input (#1669)", {
  pin <- .int_yields_spike_pin()

  # Zero spikes: clean alternate-bearing olives series stays untouched.
  clean_pin <- pin[item_code == 260]
  testthat::local_mocked_bindings(.read_input = .mock_int_yields_pin(clean_pin))
  clean_out <- suppressMessages(whep:::.read_int_yields())
  expect_true("yield_spike_replaced" %in% names(clean_out))
  expect_true(all(!clean_out$yield_spike_replaced))
  expect_equal(nrow(clean_out), nrow(clean_pin[year < 1962]))

  # All spikes: scoping to 1940 on Turkiye wheat evaluates only the spiked row.
  turkiye_pin <- pin[area_code == 223 & item_code == 15]
  testthat::local_mocked_bindings(
    .read_input = .mock_int_yields_pin(turkiye_pin)
  )
  all_spiked <- suppressMessages(whep:::.read_int_yields(years = 1940L))
  expect_equal(nrow(all_spiked), 1L)
  expect_true(all(all_spiked$yield_spike_replaced))
  expect_lt(all_spiked$yield, 1)

  # Empty input: 0-row pin and 0-row data.table both keep typed logical flag.
  empty_pin <- pin[0L]
  testthat::local_mocked_bindings(.read_input = .mock_int_yields_pin(empty_pin))
  empty_read <- suppressMessages(whep:::.read_int_yields())
  expect_equal(nrow(empty_read), 0L)
  expect_identical(empty_read$yield_spike_replaced, logical(0L))

  empty_dt <- data.table::data.table(
    year = integer(0L),
    polity_code = character(0L),
    item_prod_code = character(0L),
    yield = numeric(0L)
  )
  empty_damped <- whep:::.damp_int_yield_spikes(empty_dt)
  expect_equal(nrow(empty_damped), 0L)
  expect_identical(empty_damped$yield_spike_replaced, logical(0L))
})

test_that("a yield spike no longer becomes a back-cast tonnage spike", {
  pin <- .int_yields_spike_pin()
  testthat::local_mocked_bindings(.read_input = .mock_int_yields_pin(pin))
  int_yields <- suppressMessages(whep:::.read_int_yields())

  df <- tidyr::expand_grid(year = 1935:1961, unit = c("tonnes", "ha")) |>
    dplyr::mutate(
      area = "Turkiye",
      area_code = 223L,
      item_prod = "Wheat",
      item_prod_code = "15",
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      land_use = "cropland",
      live_anim = NA_character_,
      live_anim_code = NA_integer_,
      value = dplyr::case_when(
        unit == "ha" ~ 5e6,
        year == 1961 ~ 4.5e6,
        .default = 0
      ),
      source = dplyr::if_else(year == 1961, "FAOSTAT_prod", "LUH2_cropland")
    )

  wide <- whep:::.add_historical_yields(df, int_yields) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$year)
  tonnes <- wide |>
    dplyr::pull(tonnes, name = year)

  # Without the guard 1940 comes out ~39x its neighbours (177 Mt in the issue).
  expect_lt(tonnes[["1940"]] / tonnes[["1939"]], 1.5)
  expect_lt(tonnes[["1940"]] / tonnes[["1941"]], 1.5)
  expect_equal(wide$year[wide$yield_spike_replaced], 1940L)
})

test_that("replaced pre-1961 yields stamp source on t_ha and tonnes only (#1669)", {
  pin <- .int_yields_spike_pin()
  testthat::local_mocked_bindings(.read_input = .mock_int_yields_pin(pin))
  int_yields <- suppressMessages(whep:::.read_int_yields())

  make_df <- function(pre_source) {
    tidyr::expand_grid(year = 1935:1961, unit = c("tonnes", "ha")) |>
      dplyr::mutate(
        area = "Turkiye",
        area_code = 223L,
        item_prod = "Wheat",
        item_prod_code = "15",
        item_cbs = "Wheat and products",
        item_cbs_code = 2511L,
        land_use = "cropland",
        live_anim = NA_character_,
        live_anim_code = NA_integer_,
        value = dplyr::case_when(
          unit == "ha" ~ 5e6,
          year == 1961 ~ 4.5e6,
          .default = 0
        ),
        source = dplyr::if_else(year == 1961, "FAOSTAT_prod", pre_source)
      )
  }

  finalise_crop <- function(wide_dt) {
    for (col in c("LU", "heads", "t_LU", "t_head")) {
      wide_dt[[col]] <- NA_real_
    }
    suppressMessages(whep:::.finalise_primary(wide_dt)) |>
      tibble::as_tibble()
  }

  # 1. Legacy back-cast path + end-to-end build_primary_production(.raw_data)
  iy_unflagged <- data.table::copy(int_yields)
  iy_unflagged[, yield_spike_replaced := NULL]

  wide_legacy <- suppressMessages(
    whep:::.add_historical_yields(make_df("LUH2_cropland"), int_yields)
  )
  wide_legacy_base <- suppressMessages(
    whep:::.add_historical_yields(make_df("LUH2_cropland"), iy_unflagged)
  )
  expect_identical(wide_legacy$t_ha, wide_legacy_base$t_ha)
  expect_identical(wide_legacy$tonnes, wide_legacy_base$tonnes)
  long_legacy <- finalise_crop(wide_legacy)

  yr1940 <- long_legacy |> dplyr::filter(.data$year == 1940L)
  expect_equal(
    yr1940$source[yr1940$unit == "t_ha"],
    "LUH2_cropland:yield_spike_replaced"
  )
  expect_equal(
    yr1940$source[yr1940$unit == "tonnes"],
    "LUH2_cropland:yield_spike_replaced"
  )
  expect_equal(yr1940$source[yr1940$unit == "ha"], "LUH2_cropland")

  other_pre <- long_legacy |>
    dplyr::filter(.data$year < 1961L, .data$year != 1940L)
  expect_true(all(other_pre$source == "LUH2_cropland"))
  yr1961 <- long_legacy |> dplyr::filter(.data$year == 1961L)
  expect_true(all(yr1961$source == "FAOSTAT_prod"))

  # Survives build_primary_production(.raw_data = ...) with unchanged schema
  built <- suppressMessages(
    whep::build_primary_production(.raw_data = long_legacy)
  )
  built_base <- suppressMessages(
    whep::build_primary_production(.raw_data = finalise_crop(wide_legacy_base))
  )
  expect_identical(built$value, built_base$value)
  expect_identical(names(built), names(built_base))
  b1940 <- built |> dplyr::filter(.data$year == 1940L)
  expect_equal(
    b1940$source[b1940$unit == "t_ha"],
    "LUH2_cropland:yield_spike_replaced"
  )
  expect_equal(
    b1940$source[b1940$unit == "tonnes"],
    "LUH2_cropland:yield_spike_replaced"
  )
  expect_equal(b1940$source[b1940$unit == "ha"], "LUH2_cropland")

  # 2. SSM back-cast path stamps LUH2_SSM_cropland and stays classified imputed
  wide_ssm <- suppressMessages(
    whep:::.add_historical_yields(
      make_df("LUH2_SSM_cropland"),
      int_yields,
      backcast_method = "ssm_proxy"
    )
  )
  wide_ssm_base <- suppressMessages(
    whep:::.add_historical_yields(
      make_df("LUH2_SSM_cropland"),
      iy_unflagged,
      backcast_method = "ssm_proxy"
    )
  )
  expect_identical(wide_ssm$t_ha, wide_ssm_base$t_ha)
  expect_identical(wide_ssm$tonnes, wide_ssm_base$tonnes)
  long_ssm <- finalise_crop(wide_ssm)
  s1940 <- long_ssm |> dplyr::filter(.data$year == 1940L)
  expect_equal(
    s1940$source[s1940$unit == "t_ha"],
    "LUH2_SSM_cropland:yield_spike_replaced"
  )
  expect_equal(
    s1940$source[s1940$unit == "tonnes"],
    "LUH2_SSM_cropland:yield_spike_replaced"
  )
  expect_equal(s1940$source[s1940$unit == "ha"], "LUH2_SSM_cropland")

  built_unc <- suppressMessages(
    whep::build_primary_production(
      .raw_data = long_ssm,
      include_uncertainty = TRUE
    )
  )
  u1940 <- built_unc |>
    dplyr::filter(.data$year == 1940L, .data$unit %in% c("t_ha", "tonnes"))
  expect_true(all(u1940$imputation_status == "imputed"))
})

test_that("spike tag is not applied when direct historical tonnes or pop fallback wins (#1669)", {
  # Direct historical tonnes: .add_historical_yields preserves historical value.
  hist_df <- tibble::tibble(
    year = 1940L,
    area = "Turkiye",
    area_code = 223L,
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    land_use = "cropland",
    live_anim = NA_character_,
    live_anim_code = NA_integer_,
    unit = c("tonnes", "ha"),
    value = c(500, 100),
    source = "historical_test"
  )
  spiked_iy <- tibble::tibble(
    year = c(1940L, 1961L),
    area_code = c(223L, 223L),
    item_prod_code = c("15", "15"),
    yield = c(0.8, 0.9),
    yield_spike_replaced = c(TRUE, FALSE)
  )
  hist_wide <- suppressMessages(
    whep:::.add_historical_yields(hist_df, spiked_iy)
  )
  expect_false(hist_wide$yield_spike_replaced)
  expect_equal(hist_wide$tonnes, 500)

  # SSM fallback to pop^0.50 when int_yields has no 1961 anchor: do not tag.
  yrs <- 1958:1962
  df_pop <- tidyr::expand_grid(year = yrs, unit = c("tonnes", "ha")) |>
    dplyr::mutate(
      area = "Turkiye",
      area_code = 223L,
      item_prod = "Wheat",
      item_prod_code = "15",
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      land_use = "cropland",
      live_anim = NA_character_,
      live_anim_code = NA_integer_,
      value = dplyr::case_when(
        unit == "ha" ~ 100,
        year >= 1961L ~ 200,
        .default = 0
      ),
      source = dplyr::if_else(
        year >= 1961L,
        "FAOSTAT_prod",
        "LUH2_SSM_cropland"
      )
    )
  iy_no_anchor <- tibble::tibble(
    year = 1958:1960,
    area_code = 223L,
    item_prod_code = "15",
    yield = c(1.0, 1.1, 1.2),
    yield_spike_replaced = c(TRUE, FALSE, FALSE)
  )
  pop_wide <- tibble::tibble(
    year = yrs,
    area_code = 223L,
    pop = c(25, 26, 27, 28, 29),
    gdppc = 2000
  )
  pop_res <- suppressMessages(
    whep:::.add_historical_yields(
      df_pop,
      iy_no_anchor,
      backcast_method = "ssm_proxy",
      pop_wide = pop_wide
    )
  )
  expect_true(all(!pop_res$yield_spike_replaced))
})

test_that("yield spike tag preserves dedup rank and paddy-rice handling (#1669)", {
  bases <- c(
    "LUH2_cropland",
    "LUH2_SSM_cropland",
    "LUH2_polity_SSM_cropland",
    "historical_LUH2_cropland",
    "SSM_pop"
  )
  tagged <- paste0(bases, ":yield_spike_replaced")

  expect_equal(
    whep:::.prod_source_rank(tagged),
    whep:::.prod_source_rank(bases)
  )
  expect_true(all(whep:::.rice_source_is_paddy(tagged)))
})


# -- merge_euadb_fodder --------------------------------------------------------

test_that(".merge_euadb_fodder merges EU rows by code, not fragmenting", {
  # FAO fodder uses periodized names; EU AgriDB uses plain names. The merge
  # must align them by `area_code` so a matched crop stays a single row.
  fodder <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~t, ~t_dm, ~ha,
    2010L, "Foo (1990-2020)", 100L, "Grass", "3001", 5, 4, 10
  )
  fodder_euadb <- tibble::tribble(
    ~year, ~area, ~area_code, ~Name_Eurostat, ~Label, ~Unit, ~value,
    2010L, "Foo", 100L, "GrassEuro", "Area", "Mha", 5,
    2010L, "Foo", 100L, "GrassEuro", "Yield", "kgN/ha", 200
  )
  items_prod <- tibble::tribble(
    ~item_prod, ~item_prod_code, ~Name_Eurostat,
    "Grass", "3001", "GrassEuro"
  )

  result <- whep:::.merge_euadb_fodder(fodder, fodder_euadb, items_prod)
  # single merged row for the matched crop (not two fragments)
  expect_equal(nrow(result), 1L)
  expect_false(is.na(result$ha))
  expect_false(is.na(result$ha_euadb))
})


test_that(".merge_euadb_fodder keys the EU yield on area_code, not the label", {
  # Two areas can carry the same label -- the yield join used to be keyed on it,
  # so each area's row picked up both areas' yields and fanned out (#655). The
  # label rides along in the fixture only to show the old key had it available.
  fodder <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~t, ~t_dm, ~ha,
    2010L, "Foo", 100L, "Grass", "3001", 5, 4, 10,
    2010L, "Foo", 101L, "Grass", "3001", 7, 6, 20
  )
  fodder_euadb <- tibble::tribble(
    ~year, ~area, ~area_code, ~Name_Eurostat, ~Label, ~Unit, ~value,
    2010L, "Foo", 100L, "GrassEuro", "Area", "Mha", 5,
    2010L, "Foo", 100L, "GrassEuro", "Yield", "kgN/ha", 200,
    2010L, "Foo", 101L, "GrassEuro", "Area", "Mha", 6,
    2010L, "Foo", 101L, "GrassEuro", "Yield", "kgN/ha", 300
  )
  items_prod <- tibble::tribble(
    ~item_prod, ~item_prod_code, ~Name_Eurostat,
    "Grass", "3001", "GrassEuro"
  )

  result <- whep:::.merge_euadb_fodder(fodder, fodder_euadb, items_prod)

  expect_equal(nrow(result), 2L)
  expect_equal(
    result$kgnha_euadb[result$area_code == 100L],
    200
  )
  expect_equal(
    result$kgnha_euadb[result$area_code == 101L],
    300
  )
})


test_that(".combine_fodder keeps one row per area_code and item (#655)", {
  # FAO labels are periodized, so one `area_code` carries several labels over a
  # series. While the label was a grouping key, `.fill_fodder_gaps()`'s cross
  # join gave every label the full year span, and the country ended up with one
  # full-area copy of each item per label -- Egypt (59) had three in 1961.
  i_fodder <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~value,
    1961L, "Egypt (1925-1967)", 59L, "Clover", "640", 100,
    1962L, "Egypt", 59L, "Clover", "640", 120
  )
  fodder_euadb <- tibble::tibble(
    year = integer(),
    area = character(),
    area_code = integer(),
    Name_Eurostat = character(),
    Label = character(),
    Unit = character(),
    value = numeric()
  )
  dm_yield <- tibble::tribble(
    ~year, ~area_code, ~yield_dm,
    1961L, 59L, 4,
    1962L, 59L, 4
  )
  items_prod <- tibble::tribble(
    ~item_prod, ~item_prod_code, ~Name_biomass, ~Name_Eurostat,
    "Clover", "640", "Clover biomass", NA_character_
  )
  biomass <- tibble::tribble(
    ~Name_biomass, ~Product_kgDM_kgFM, ~Product_kgN_kgDM,
    "Clover biomass", 0.2, 0.03
  )

  result <- whep:::.combine_fodder(
    i_fodder,
    fodder_euadb,
    dm_yield,
    items_prod,
    biomass
  )

  dups <- result |>
    dplyr::count(year, area_code, item_prod_code, unit) |>
    dplyr::filter(n > 1L)
  expect_equal(nrow(dups), 0L)
  # one label per (year, area_code), taken from the polity crosswalk for that
  # year -- the same rule `.aggregate_to_polities()` labels a bucket by
  expect_equal(
    nrow(dplyr::distinct(result, year, area_code, area)),
    2L
  )
  expect_false(any(is.na(result$area)))
})


test_that(".combine_fodder ignores dm_yield years no fodder source covers", {
  # `dm_yield` spans every FAOSTAT year, the fodder sources do not: 7705 of its
  # keys carry no fodder record. They used to arrive as `NA`-label rows and be
  # dropped by `.fill_fodder_gaps()`'s `!is.na(area)`; now that the drop keys on
  # `area_code`, which they do have, the join type is what keeps them out -- and
  # they must stay out, or the cross join fabricates a fodder series for a year
  # no source covers.
  i_fodder <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~value,
    1961L, "Egypt (1925-1967)", 59L, "Clover", "640", 100
  )
  fodder_euadb <- tibble::tibble(
    year = integer(),
    area = character(),
    area_code = integer(),
    Name_Eurostat = character(),
    Label = character(),
    Unit = character(),
    value = numeric()
  )
  dm_yield <- tibble::tribble(
    ~year, ~area_code, ~yield_dm,
    1961L, 59L, 4,
    # a year, and an area, the fodder sources say nothing about
    2020L, 59L, 4,
    1961L, 100L, 4
  )
  items_prod <- tibble::tribble(
    ~item_prod, ~item_prod_code, ~Name_biomass, ~Name_Eurostat,
    "Clover", "640", "Clover biomass", NA_character_
  )
  biomass <- tibble::tribble(
    ~Name_biomass, ~Product_kgDM_kgFM, ~Product_kgN_kgDM,
    "Clover biomass", 0.2, 0.03
  )

  result <- whep:::.combine_fodder(
    i_fodder,
    fodder_euadb,
    dm_yield,
    items_prod,
    biomass
  )

  expect_equal(sort(unique(result$year)), 1961)
  expect_equal(unique(result$area_code), 59L)
})

.carried_fodder_fixture <- function() {
  list(
    # Area 59 reports FAOSTAT tonnage to 2011, area 60 only from 2012; area 100
    # is an EU country whose hectares and tonnage come from EU AgriDB, which
    # runs to 2013 and so sets the year universe.
    i_fodder = tibble::tribble(
      ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~value,
      2010L, "Egypt", 59L, "Clover", "640", 100,
      2011L, "Egypt", 59L, "Clover", "640", 120,
      2012L, "Eritrea", 60L, "Clover", "640", 80,
      2013L, "Eritrea", 60L, "Clover", "640", 90,
      2010L, "Spain", 100L, "Alfalfa", "641", 500,
      2011L, "Spain", 100L, "Alfalfa", "641", 520
    ),
    fodder_euadb = tidyr::expand_grid(
      year = 2010:2013,
      Label = c("Area", "Yield")
    ) |>
      dplyr::mutate(
        area = "Spain",
        area_code = 100L,
        Name_Eurostat = "AlfEuro",
        Unit = dplyr::if_else(Label == "Area", "Mha", "kgN/ha"),
        value = dplyr::if_else(Label == "Area", 1e-4, 150)
      ),
    dm_yield = tidyr::expand_grid(
      year = 2010:2013,
      area_code = c(59L, 60L, 100L)
    ) |>
      dplyr::mutate(yield_dm = 4 + (year - 2010) / 10),
    items_prod = tibble::tribble(
      ~item_prod, ~item_prod_code, ~Name_biomass, ~Name_Eurostat,
      "Clover", "640", "Clover biomass", NA_character_,
      "Alfalfa", "641", "Alfalfa biomass", "AlfEuro"
    ),
    biomass = tibble::tribble(
      ~Name_biomass, ~Product_kgDM_kgFM, ~Product_kgN_kgDM,
      "Clover biomass", 0.2, 0.03,
      "Alfalfa biomass", 0.25, 0.03
    )
  )
}

test_that(".combine_fodder labels a carried fodder area (#1027)", {
  # FAOSTAT fodder tonnage ends in 2012 while EU AgriDB runs to 2019, so from
  # 2013 every non-EU fodder area is the 2012 one held flat. It used to read
  # `DM_yield_estimate`, the same label an area interpolated between two
  # FAOSTAT anchors gets, so the switch was invisible in `source`.
  fx <- .carried_fodder_fixture()
  result <- whep:::.combine_fodder(
    fx$i_fodder,
    fx$fodder_euadb,
    fx$dm_yield,
    fx$items_prod,
    fx$biomass
  )
  src <- result |>
    dplyr::filter(unit == "ha") |>
    dplyr::select(year, area_code, source, value) |>
    dplyr::arrange(area_code, year)

  egypt <- dplyr::filter(src, area_code == 59L)
  expect_equal(
    egypt$source,
    c(
      "FAOSTAT_prod",
      "FAOSTAT_prod",
      "DM_yield_estimate_carried_forward",
      "DM_yield_estimate_carried_forward"
    )
  )
  # the label is honest: the area is the 2011 one, unchanged
  expect_equal(egypt$value[3:4], rep(egypt$value[[2]], 2))

  eritrea <- dplyr::filter(src, area_code == 60L)
  expect_equal(
    eritrea$source[1:2],
    rep("DM_yield_estimate_carried_backward", 2)
  )
  expect_equal(eritrea$value[1:2], rep(eritrea$value[[3]], 2))
})

test_that(".combine_fodder labels EU AgriDB numbers as EuropeAgriDB (#1027)", {
  # Where EU AgriDB supplies both the hectares and the tonnage, the row is EU
  # AgriDB's whether or not FAOSTAT also reported a tonnage that year. Keying
  # the label on the FAOSTAT tonnage relabelled every EU fodder row
  # `EuropeAgriDB` the year FAOSTAT's series ended, with no number changing.
  fx <- .carried_fodder_fixture()
  result <- whep:::.combine_fodder(
    fx$i_fodder,
    fx$fodder_euadb,
    fx$dm_yield,
    fx$items_prod,
    fx$biomass
  )
  spain <- dplyr::filter(result, area_code == 100L)

  expect_equal(unique(spain$source), "EuropeAgriDB")
  expect_equal(
    spain |> dplyr::filter(unit == "ha") |> dplyr::pull(value),
    rep(100, 4)
  )
})


# -- EU AgriDB area split across a shared Eurostat label (#654) ----------------

# One EU AgriDB area is reported per Eurostat label, and several FAOSTAT fodder
# items can share a label (seven share "Other plants harvested green from
# arable land"). The area has to be divided among them, never copied onto each:
# Portugal 2015 carried the same 349,940 ha on four items (#654).
# EU AgriDB reports the label at 1000 ha in every year, as the real source does
# for every year the FAO fodder series covers.
.fodder_split_fixture <- function(i_fodder) {
  fodder_euadb <- tidyr::expand_grid(
    year = 2008:2010,
    tibble::tribble(
      ~Label, ~Unit, ~value,
      "Harvested area", "Mha", 0.001,
      "Yield", "kg N / ha", 100
    )
  ) |>
    dplyr::mutate(
      area = "Foo",
      area_code = 100L,
      Name_Eurostat = "Green n.e.c."
    )
  list(
    i_fodder = i_fodder,
    fodder_euadb = fodder_euadb,
    dm_yield = tibble::tibble(year = 2008:2010, area_code = 100L, yield_dm = 4),
    items_prod = tibble::tribble(
      ~item_prod                 , ~item_prod_code, ~Name_biomass   , ~Name_Eurostat,
      "Cabbage for fodder"       , "637"          , "Fodder biomass", "Green n.e.c.",
      "Forage products"          , "651"          , "Fodder biomass", "Green n.e.c.",
      "Forage and silage, maize" , "636"          , "Fodder biomass", "Green maize"
    ),
    biomass = tibble::tribble(
      ~Name_biomass, ~Product_kgDM_kgFM, ~Product_kgN_kgDM,
      "Fodder biomass", 0.2, 0.03
    )
  )
}

# The 2010 area of the two items sharing the EU AgriDB label.
.fodder_split_run <- function(fx, ...) {
  whep:::.combine_fodder(
    fx$i_fodder,
    fx$fodder_euadb,
    fx$dm_yield,
    fx$items_prod,
    fx$biomass,
    ...
  ) |>
    dplyr::filter(unit == "ha", year == 2010L, item_prod_code != "636") |>
    dplyr::arrange(item_prod_code)
}

test_that("an EU AgriDB area with no FAO item mix is split, not copied", {
  # FAO reports fodder for the country, but none for the two items sharing the
  # label -- the branch that set `ha_share = 1` on every item.
  fx <- .fodder_split_fixture(tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~value,
    2010L, "Foo", 100L, "Forage and silage, maize", "636", 100
  ))

  result <- .fodder_split_run(fx)

  expect_equal(sum(result$value), 1000)
  expect_equal(result$value, c(500, 500))
})

test_that("item shares carried from different years still sum to one", {
  # Each item is the only one FAO reports in its year, so each carries a share
  # of 1 into 2010, when only EU AgriDB reports.
  fx <- .fodder_split_fixture(tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~value,
    2008L, "Foo", 100L, "Cabbage for fodder", "637", 100,
    2009L, "Foo", 100L, "Forage products", "651", 300
  ))

  result <- .fodder_split_run(fx)

  expect_equal(sum(result$value), 1000)
})

test_that("fodder_split chooses between the FAO item mix and an even split", {
  fx <- .fodder_split_fixture(tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~value,
    2010L, "Foo", 100L, "Cabbage for fodder", "637", 100,
    2010L, "Foo", 100L, "Forage products", "651", 300
  ))

  fao_mix <- .fodder_split_run(fx)
  equal <- .fodder_split_run(fx, fodder_split = "equal")

  expect_equal(fao_mix$value, c(250, 750))
  expect_equal(equal$value, c(500, 500))
  expect_error(
    .fodder_split_run(fx, fodder_split = "copy"),
    class = "rlang_error"
  )
})


# -- EU AgriDB region crosswalk ------------------------------------------------

# `.read_fodder_euadb()` resolves the source's `Region` through
# `regions_full$ADB_Region`. A missing key leaves `area_code` NA and
# `.fill_fodder_gaps()`'s `dt[!is.na(area)]` then discards the rows in silence,
# so the country falls back to the dry-matter-yield estimator while its peers
# use the source. `AT` and `GB` were missing, costing 2030 rows -- 8.8% of the
# input -- for Austria and the United Kingdom over 1961-2019 (#585).
#
# The 28 codes are the distinct `Region` values of the `eu-agridb-fodder` pin,
# read on 2026-08-07. They are listed here rather than read from the pin so
# the check stays offline; a region the pin adds later is caught at runtime by
# `.warn_unmapped_adb_regions()` instead.

test_that("polity_regions keys every EU AgriDB region, incl. AT and GB", {
  euadb_regions <- c(
    "AT",
    "BE",
    "BE_LU",
    "BG",
    "CZ",
    "CZ_SK",
    "DE",
    "DK",
    "EE",
    "ES",
    "FI",
    "FR",
    "GB",
    "GR",
    "HR",
    "HU",
    "IE",
    "IT",
    "LT",
    "LU",
    "LV",
    "NL",
    "PL",
    "PT",
    "RO",
    "SE",
    "SI",
    "SK"
  )
  keys <- whep::polity_regions$adb_region

  expect_equal(setdiff(euadb_regions, keys), character(0))

  lut <- whep:::.adb_region_area_lookup()
  austria <- lut |> dplyr::filter(.data$adb_region == "AT")
  expect_equal(austria$area_code, 11L)

  uk <- lut |> dplyr::filter(.data$adb_region == "GB")
  expect_equal(uk$area_code, 229L)
})

test_that("an ADB region resolving to no area warns and is named", {
  euadb <- tibble::tribble(
    ~adb_region, ~area_code,
    "XX",        NA_integer_,
    "XX",        NA_integer_,
    "FR",        68L
  )

  expect_warning(
    result <- whep:::.warn_unmapped_adb_regions(euadb),
    "XX"
  )
  # the warning names how many rows go, and passes the table through untouched
  expect_warning(whep:::.warn_unmapped_adb_regions(euadb), "2 fodder rows")
  expect_equal(result, euadb)
})

test_that(".read_fodder_euadb warns on a region it cannot resolve", {
  # The warning is only useful if the reader is actually wired to it, so drive
  # the reader itself over a stubbed pin rather than the helper alone.
  fake_pin <- tibble::tribble(
    ~Region, ~Crop,   ~Year, ~Value, ~Label,           ~Unit,
    "FR",    "G3000", 2000L, 1.0,    "Harvested area", "Mha",
    "ZZ",    "G3000", 2000L, 2.0,    "Harvested area", "Mha"
  )
  testthat::local_mocked_bindings(
    .read_input = function(...) fake_pin
  )

  expect_warning(result <- whep:::.read_fodder_euadb(), "ZZ")
  expect_equal(result$area_code, c(68L, NA_integer_))
})

test_that("a fully mapped ADB table passes through without a warning", {
  euadb <- tibble::tribble(
    ~adb_region, ~area_code,
    "FR",        68L,
    "DE",        79L
  )

  expect_no_warning(result <- whep:::.warn_unmapped_adb_regions(euadb))
  expect_equal(result, euadb)
})

test_that(".adb_region_area_lookup derives all 28 EU AgriDB regions from polity_regions", {
  lut <- whep:::.adb_region_area_lookup()
  pr_adb <- sort(unique(stats::na.omit(whep::polity_regions$adb_region)))

  expect_identical(nrow(lut), 28L)
  expect_false(anyDuplicated(lut$adb_region) > 0L)
  expect_setequal(lut$adb_region, pr_adb)
  expect_false(anyNA(lut$area_code))
})


# -- combine_primary -----------------------------------------------------------

test_that(".combine_primary_raw aggregates and keeps item_prod columns", {
  fao_combined <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~unit, ~value,
    2000L, "Spain", 203L, "Wheat", 15L, "t", 5000,
    2000L, "Spain", 203L, "Wheat", 15L, "ha", 200
  ) |>
    dplyr::mutate(source = NA_character_)

  fao_liv_all <- tibble::tibble(
    year = integer(),
    area = character(),
    area_code = integer(),
    item_prod = character(),
    item_prod_code = integer(),
    unit = character(),
    value = double(),
    source = character()
  )

  result <- whep:::.combine_primary_raw(
    fao_combined,
    fao_liv_all
  )
  expect_true("item_prod" %in% names(result))
  expect_true("item_prod_code" %in% names(result))
  expect_true("source" %in% names(result))
  expect_equal(nrow(result), 2L)
  # NA source gets tagged as FAOSTAT
  expect_true(all(result$source == "FAOSTAT_prod"))
})


# -- deduplication regression tests -------------------------------------------

test_that(".collapse_yield_rows aggregates duplicate key rows", {
  df <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~live_anim_code, ~unit, ~t, ~fu, ~yield_c, ~source, ~Multi_type, ~live_anim,
    2010L, "Spain", 203L, "Milk", 951L, "946", "t_LU", 8, 4, 2, NA_character_, NA_character_, NA_character_,
    2010L, "Spain", 203L, "Milk", 951L, "946", "t_LU", 12, 6, 2, "FAOSTAT_prod", "Primary", "Buffalo",
    2010L, "Spain", 203L, "Wheat", 15L, NA_character_, "t_ha", 20, 10, 2, "FAOSTAT_prod", NA_character_, NA_character_
  )

  result <- whep:::.collapse_yield_rows(df)

  expect_equal(nrow(result), 2L)

  milk <- result |>
    dplyr::filter(item_prod == "Milk")

  expect_equal(milk$t, 20)
  expect_equal(milk$fu, 10)
  expect_equal(milk$yield_c, 2)
  expect_equal(milk$source, "FAOSTAT_prod")
  expect_equal(milk$Multi_type, "Primary")
  expect_equal(milk$live_anim, "Buffalo")
})

test_that(".collapse_cbs_ratio_rows aggregates duplicate ratio rows", {
  df <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~item_cbs, ~item_cbs_code, ~live_anim, ~live_anim_code, ~unit, ~group, ~t, ~fu, ~yield_c, ~yield_glo, ~t_cbs, ~prod_cbs_ratio, ~prod_cbs_count, ~sumprod_cbs_ratio, ~source, ~Multi_type,
    2010L, "Spain", 203L, "Wheat", 15L, "Wheat and products", 2511L, NA_character_, NA_character_, "t_ha", "Crop products", 8, 4, 2, 2, 20, 0.4, 2, 0.4, NA_character_, NA_character_,
    2010L, "Spain", 203L, "Wheat", 15L, "Wheat and products", 2511L, NA_character_, NA_character_, "t_ha", "Crop products", 12, 6, 2, 2, 20, 0.6, 2, 0.6, "FAOSTAT_prod", "Primary"
  )

  result <- whep:::.collapse_cbs_ratio_rows(df)

  expect_equal(nrow(result), 1L)
  expect_equal(result$t, 20)
  expect_equal(result$fu, 10)
  expect_equal(result$yield_c, 2)
  expect_equal(result$yield_glo, 2)
  expect_equal(result$t_cbs, 40)
  expect_equal(result$prod_cbs_ratio, 0.5)
  expect_equal(result$prod_cbs_count, 2)
  expect_equal(result$sumprod_cbs_ratio, 0.5)
  expect_equal(result$source, "FAOSTAT_prod")
  expect_equal(result$Multi_type, "Primary")
})

test_that(".collapse_cbs_ratio_rows keeps an all-missing tonnage missing", {
  # `.impute_missing_values()` keys every imputation on `is.na(t)` and
  # `is.na(fu)`. Summing with `na.rm = TRUE` turned a missing tonnage into 0,
  # so the imputation never ran and the row was dropped as `t2 == 0`
  # (whep#1436).
  df <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_prod, ~item_prod_code, ~item_cbs,            ~item_cbs_code, ~live_anim,    ~live_anim_code, ~unit,  ~group,          ~t,  ~fu, ~yield_c, ~yield_glo, ~t_cbs, ~prod_cbs_ratio, ~prod_cbs_count, ~sumprod_cbs_ratio, ~source,        ~Multi_type,
    2010L, "Spain", 203L,       "Wheat",    15L,             "Wheat and products", 2511L,          NA_character_, NA_character_,   "t_ha", "Primary crops", NA,  4,   NA,       2,          20,     NA,              1,               NA,                 "FAOSTAT_prod", NA_character_,
    2010L, "Spain", 203L,       "Barley",   44L,             "Barley and products", 2513L,         NA_character_, NA_character_,   "t_ha", "Primary crops", 6,   NA,  NA,       2,          20,     0.3,             1,               0.3,                "FAOSTAT_prod", NA_character_,
    2010L, "Spain", 203L,       "Barley",   44L,             "Barley and products", 2513L,         NA_character_, NA_character_,   "t_ha", "Primary crops", 4,   NA,  NA,       2,          20,     0.2,             1,               0.2,                "FAOSTAT_prod", NA_character_
  )

  result <- whep:::.collapse_cbs_ratio_rows(df)
  wheat <- result |> dplyr::filter(item_prod_code == 15L)
  barley <- result |> dplyr::filter(item_prod_code == 44L)

  expect_true(is.na(wheat$t))
  expect_equal(wheat$fu, 4)
  expect_equal(barley$t, 10)
  expect_true(is.na(barley$fu))
})

test_that("a crop with hectares but no tonnage is imputed, not dropped", {
  # Reported hectares and tonnage in 2010 and 2012, hectares only in 2011.
  # The 2011 tonnage is WHEP's estimate (fu * interpolated yield), so it must
  # neither be dropped nor keep the `FAOSTAT_prod` label its hectares carried
  # (whep#1436).
  df <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_prod, ~item_prod_code, ~item_cbs,            ~item_cbs_code, ~live_anim,    ~live_anim_code, ~unit,  ~group,          ~t,  ~fu, ~yield_c, ~yield_glo, ~t_cbs, ~source,        ~Multi_type,   ~source_yield_c,
    2010L, "Spain", 203L,       "Wheat",    15L,             "Wheat and products", 2511L,          NA_character_, NA_character_,   "t_ha", "Primary crops", 20,  10,  2,        2,          20,     "FAOSTAT_prod", NA_character_, "Original",
    2011L, "Spain", 203L,       "Wheat",    15L,             "Wheat and products", 2511L,          NA_character_, NA_character_,   "t_ha", "Primary crops", NA,  10,  3,        3,          30,     "FAOSTAT_prod", NA_character_, "Original",
    2012L, "Spain", 203L,       "Wheat",    15L,             "Wheat and products", 2511L,          NA_character_, NA_character_,   "t_ha", "Primary crops", 40,  10,  4,        4,          40,     "FAOSTAT_prod", NA_character_, "Original"
  )

  result <- df |>
    whep:::.compute_cbs_ratios() |>
    whep:::.impute_missing_values() |>
    tibble::as_tibble()
  imputed <- result |> dplyr::filter(year == 2011L)

  expect_equal(sort(result$year), c(2010L, 2011L, 2012L))
  expect_equal(imputed$t2, 30)
  expect_equal(imputed$fu2, 10)
  expect_equal(imputed$source, "imputed_yield")
  expect_equal(
    result |> dplyr::filter(year != 2011L) |> dplyr::pull(source),
    c("FAOSTAT_prod", "FAOSTAT_prod")
  )
})

test_that(".impute_missing_values keeps a reconstruction source", {
  # Only the `FAOSTAT_prod` claim is false on an imputed tonnage; a
  # reconstruction label already says the row is WHEP's own (whep#1436).
  df <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_prod, ~item_prod_code, ~item_cbs,            ~item_cbs_code, ~live_anim,    ~live_anim_code, ~unit,  ~group,          ~t, ~fu, ~yield_c, ~yield_glo, ~t_cbs, ~prod_cbs_ratio, ~sumprod_cbs_ratio, ~source,        ~Multi_type,   ~source_yield_c,
    2011L, "Spain", 203L,       "Wheat",    "15",            "Wheat and products", 2511L,          NA_character_, NA_character_,   "t_ha", "Primary crops", NA, 10,  3,        3,          30,     1,               1,                  "EuropeAgriDB", NA_character_, "Original",
    2011L, "Spain", 203L,       "Barley",   "44",            "Barley and products", 2513L,         NA_character_, NA_character_,   "t_ha", "Primary crops", NA, 10,  3,        3,          30,     1,               1,                  "FAOSTAT_prod", NA_character_, "Original"
  )

  result <- whep:::.impute_missing_values(df)

  expect_equal(result$t2, c(30, 30))
  expect_equal(result$source, c("EuropeAgriDB", "imputed_yield"))
})

test_that(".compute_cbs_ratios handles duplicate year rows without warning", {
  df <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~item_cbs, ~item_cbs_code, ~live_anim, ~live_anim_code, ~unit, ~group, ~t, ~fu, ~yield_c, ~yield_glo, ~t_cbs, ~source, ~Multi_type,
    2010L, "Spain", 203L, "Wheat", 15L, "Wheat and products", 2511L, NA_character_, NA_character_, "t_ha", "Crop products", 8, 4, 2, 2, 20, "FAOSTAT_prod", NA_character_,
    2010L, "Spain", 203L, "Wheat", 15L, "Wheat and products", 2511L, NA_character_, NA_character_, "t_ha", "Crop products", 12, 6, 2, 2, 20, "FAOSTAT_prod", "Primary"
  )

  result <- expect_no_warning(
    whep:::.compute_cbs_ratios(df)
  )

  expect_equal(nrow(result), 1L)
  expect_equal(result$prod_cbs_count, 2)
})


# -- .fill_yields item join ----------------------------------------------------

test_that(".fill_yields joins items_prod by item_prod_code only", {
  items_prod <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code, ~group,
    "15", 2511L, "Primary crops",
    "305", 2570L, "Primary crops"
  )

  yield_data <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code,
    ~live_anim_code, ~unit, ~t, ~fu, ~yield_c,
    ~source, ~Multi_type, ~live_anim, ~yield_glo,
    2000L, "Spain", 203L, "Wheat WRONG NAME", "15",
    NA_character_, "t_ha", 100, 50, 2,
    "FAOSTAT_prod", NA_character_, NA_character_, 2
  )

  result <- dplyr::left_join(
    yield_data,
    items_prod |>
      dplyr::select(item_prod_code, item_cbs_code, group) |>
      dplyr::distinct(item_prod_code, .keep_all = TRUE),
    by = "item_prod_code"
  )
  expect_equal(result$item_cbs_code, 2511L)
  expect_equal(result$group, "Primary crops")
})


# -- year range defaults -------------------------------------------------------

test_that("build_primary_production defaults to end_year 2023", {
  formals_prod <- formals(whep::build_primary_production)
  expect_equal(formals_prod$end_year, 2023)
})

test_that(".extend_historical keeps modern rows when LUH2 land columns are absent", {
  primary <- tibble::tibble(
    year = 2023L,
    area = "Spain",
    area_code = 203L,
    item_prod = "Wheat",
    item_prod_code = 15L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_integer_,
    unit = "tonnes",
    value = 100,
    source = "FAOSTAT_prod"
  )
  years <- tibble::tibble(year = 2023L)
  land <- tibble::tibble(
    year = 2023L,
    area = "Spain",
    Land_Use = "urban",
    Area_Mha = 1
  )

  result <- whep:::.extend_historical(primary, years, land)

  expect_equal(nrow(result), 1L)
  expect_equal(result$year, 2023L)
  expect_equal(result$value, 100)
})

test_that(".extend_historical matches LUH2 land by area_code, not name", {
  # Production calls the country "Türkiye"; LUH2 calls it "Turkey".
  # Joining by name would drop it; joining by area_code keeps it and
  # back-casts the pre-1962 (NA) years from the cropland proxy.
  primary <- tibble::tibble(
    year = c(1959L, 1960L, 1961L),
    area = "Türkiye",
    area_code = 99L,
    item_prod = "Wheat",
    item_prod_code = 15L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_integer_,
    unit = "tonnes",
    value = c(NA, NA, 100),
    source = "FAOSTAT_prod"
  )
  years <- tibble::tibble(year = c(1959L, 1960L, 1961L))
  land <- tibble::tibble(
    year = c(1959L, 1960L, 1961L),
    area = "Turkey",
    area_code = 99L,
    Land_Use = "c3ann",
    Area_Mha = c(8, 9, 10)
  )

  result <- whep:::.extend_historical(primary, years, land) |>
    dplyr::filter(area_code == 99L) |>
    dplyr::arrange(year)

  # All three years populated; none lost to the name mismatch.
  expect_equal(result$year, c(1959L, 1960L, 1961L))
  expect_false(anyNA(result$value))
  expect_equal(result$value[result$year == 1961L], 100)
  expect_true(all(result$value > 0))
})

test_that(".extend_historical takes a historical land table at the seam", {
  # whep#761: the pre-1962 area half of the back-cast was measured on
  # present-day borders. `land_wide` lets the historical producer hand the seam
  # the same shape measured on each year's own borders. Growth is 2x here
  # against the pin's 1.25x, so the back-cast value has to follow the table it
  # was given, and the `source` label has to say which one that was.
  primary <- tibble::tibble(
    year = c(1959L, 1960L, 1961L),
    area = "Ruritania",
    area_code = 99L,
    item_prod = "Wheat",
    item_prod_code = 15L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_integer_,
    unit = "tonnes",
    value = c(NA, NA, 100),
    source = "FAOSTAT_prod"
  )
  years <- tibble::tibble(year = c(1959L, 1960L, 1961L))
  land <- tibble::tibble(
    year = c(1959L, 1960L, 1961L),
    area = "Ruritania",
    area_code = 99L,
    Land_Use = "c3ann",
    Area_Mha = c(8, 9, 10)
  )
  historical <- tibble::tibble(
    year = c(1959L, 1960L, 1961L),
    area_code = 99L,
    Cropland = c(2.5, 5, 10),
    Pasture = 0,
    agriland = c(2.5, 5, 10)
  )

  default <- whep:::.extend_historical(primary, years, land) |>
    dplyr::filter(area_code == 99L, unit == "tonnes") |>
    dplyr::arrange(year)
  historic <- whep:::.extend_historical(
    primary,
    years,
    land,
    land_wide = historical
  ) |>
    dplyr::filter(area_code == 99L, unit == "tonnes") |>
    dplyr::arrange(year)

  expect_equal(default$value, c(80, 90, 100))
  expect_equal(historic$value, c(25, 50, 100))
  expect_equal(default$source[1:2], rep("LUH2_cropland", 2))
  expect_equal(historic$source[1:2], rep("LUH2_polity_cropland", 2))
  # The reported year is the anchor and cannot move under either land table.
  expect_equal(default$value[3], historic$value[3])
  expect_equal(default$source[3], historic$source[3])
})

test_that(".extend_historical can leave pre-1962 meat nes (1166) un-back-cast", {
  # whep#1538: FAO's 1166 "Meat nes" includes marine mammals (FAO 1994, ch. 17), and in whaling countries its 1961 anchor is mostly whale meat. The
  # default carries that anchor back on agricultural land; `"none"` leaves the
  # back-cast years empty while every other item, and 1166's own reported
  # years, are untouched.
  item_row <- function(code, name, value) {
    tibble::tibble(
      year = c(1959L, 1960L, 1961L),
      area = "Ruritania",
      area_code = 99L,
      item_prod = name,
      item_prod_code = code,
      item_cbs = "Meat, Other",
      item_cbs_code = 2735L,
      live_anim = "Animals live nes",
      live_anim_code = 1171L,
      unit = "tonnes",
      value = value,
      source = c(NA, NA, "FAOSTAT_prod")
    )
  }
  primary <- dplyr::bind_rows(
    item_row(1166L, "Meat nes", c(NA, NA, 100)),
    item_row(1176L, "Snails", c(NA, NA, 10))
  )
  years <- tibble::tibble(year = c(1959L, 1960L, 1961L))
  land <- tibble::tibble(
    year = rep(c(1959L, 1960L, 1961L), 2),
    area = "Ruritania",
    area_code = 99L,
    Land_Use = rep(c("c3ann", "pastr"), each = 3),
    Area_Mha = c(4, 4.5, 5, 4, 4.5, 5)
  )

  default <- whep:::.extend_historical(primary, years, land) |>
    dplyr::arrange(item_prod_code, year)
  none <- whep:::.extend_historical(
    primary,
    years,
    land,
    meat_nes_backcast = "none"
  ) |>
    dplyr::arrange(item_prod_code, year)

  meat_default <- dplyr::filter(default, item_prod_code == 1166L)
  expect_equal(meat_default$value, c(80, 90, 100))
  expect_equal(meat_default$source[1:2], rep("LUH2_agriland", 2))

  meat_none <- dplyr::filter(none, item_prod_code == 1166L)
  expect_equal(meat_none$year, 1961L)
  expect_equal(meat_none$value, 100)
  expect_equal(meat_none$source, "FAOSTAT_prod")

  expect_equal(
    dplyr::filter(none, item_prod_code == 1176L),
    dplyr::filter(default, item_prod_code == 1176L)
  )
})

test_that(".extend_historical keeps an observed pre-1962 meat nes row", {
  # Only the land-driven years are dropped: a 1166 value supplied as harmonized
  # historical data is an observation and survives `"none"`.
  primary <- tibble::tibble(
    year = c(1959L, 1960L, 1961L),
    area = "Ruritania",
    area_code = 99L,
    item_prod = "Meat nes",
    item_prod_code = 1166L,
    item_cbs = "Meat, Other",
    item_cbs_code = 2735L,
    live_anim = "Animals live nes",
    live_anim_code = 1171L,
    unit = "tonnes",
    value = c(70, NA, 100),
    source = c("historical_census", NA, "FAOSTAT_prod")
  )
  years <- tibble::tibble(year = c(1959L, 1960L, 1961L))
  land <- tibble::tibble(
    year = c(1959L, 1960L, 1961L),
    area = "Ruritania",
    area_code = 99L,
    Land_Use = "pastr",
    Area_Mha = c(8, 9, 10)
  )

  result <- whep:::.extend_historical(
    primary,
    years,
    land,
    meat_nes_backcast = "none"
  ) |>
    dplyr::arrange(year)

  expect_equal(result$year, c(1959L, 1961L))
  expect_equal(result$value, c(70, 100))
  expect_equal(result$source, c("historical_census", "FAOSTAT_prod"))
})

test_that("build_primary_production rejects an unknown meat_nes_backcast", {
  expect_error(
    build_primary_production(meat_nes_backcast = "whaling"),
    class = "rlang_error"
  )
})

test_that(".historical_land_wide is NULL unless the method asks for it", {
  expect_null(whep:::.historical_land_wide("present_day", 1850:1961))
  # Nothing before 1962 is requested, so there is nothing to back-cast and the
  # expensive gridded read is skipped even under the historical method.
  expect_null(whep:::.historical_land_wide("historical_polity", 1990:2000))
})

test_that("a stale historical-land pin aborts instead of shortening the series", {
  # The pin covers the whole back-cast span by construction, so a missing year
  # means it is stale against the polities snapshot that produced it. Returning
  # the short series would silently drop those years from the back-cast, which
  # is the failure this abort exists to prevent. Offline: the reader is mocked,
  # never called for real.
  # `polity_code` is part of the pin's schema and is deliberately unlabelled
  # here, so the snapshot-drift guard beside this one stays quiet and the year
  # gap is the only thing under test.
  short <- tibble::tibble(
    year = 1850:1900,
    area_code = 238L,
    polity_code = NA_character_,
    Cropland = 1,
    Pasture = 1,
    agriland = 2
  )
  testthat::with_mocked_bindings(
    expect_error(
      whep:::.historical_land_wide("historical_polity", 1850:1961),
      "does not cover"
    ),
    .read_input = function(...) short,
    .package = "whep"
  )

  # ...and it does NOT abort when the pin covers everything asked for.
  testthat::with_mocked_bindings(
    expect_equal(
      nrow(whep:::.historical_land_wide("historical_polity", 1850:1900)),
      51L
    ),
    .read_input = function(...) short,
    .package = "whep"
  )
})

test_that("a pin built on another polities snapshot warns at the seam", {
  # A year gap is not how the pin actually goes stale: a re-synced snapshot
  # leaves every year and every bucket in place and changes the territory each
  # row was measured on. The guard has to reach that through
  # `.historical_land_wide()`, not only when called directly, and it must not
  # swallow the series while doing it (whep#905). Offline: the reader is
  # mocked and the check reads package data only.
  stale <- tibble::tibble(
    year = 1850:1851,
    area_code = 238L,
    polity_code = "ZZZ-1234-5678",
    Cropland = 1,
    Pasture = 1,
    agriland = 2
  )
  testthat::with_mocked_bindings(
    {
      expect_warning(
        out <- whep:::.historical_land_wide("historical_polity", 1850:1851),
        "polities"
      )
      expect_equal(nrow(out), 2L)
      expect_equal(unique(out$polity_code), "ETH-1993-2025")
    },
    .read_input = function(...) stale,
    .package = "whep"
  )
})

test_that(".extend_historical warns about areas with no LUH2 land match", {
  primary <- tibble::tibble(
    year = c(1960L, 1961L),
    area = "Atlantis",
    area_code = 999L,
    item_prod = "Wheat",
    item_prod_code = 15L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_integer_,
    unit = "tonnes",
    value = c(NA, 100),
    source = "FAOSTAT_prod"
  )
  years <- tibble::tibble(year = c(1960L, 1961L))
  land <- tibble::tibble(
    year = c(1960L, 1961L),
    area = "Spain",
    area_code = 203L,
    Land_Use = "c3ann",
    Area_Mha = c(9, 10)
  )

  expect_warning(
    whep:::.extend_historical(primary, years, land),
    "no LUH2 land"
  )
})

test_that(".extend_historical warns about areas whose LUH2 land is zero", {
  # Nauru matches a LUH2 land row, but LUH2 at 0.5 degrees gives it no crop
  # or pasture fraction, so the proxy is zero in every pre-1962 year and
  # fill_proxy_growth() cannot back-cast it -- exactly as silently as an
  # unmatched area used to be (whep#548).
  primary <- tibble::tibble(
    year = c(1960L, 1961L),
    area = "Nauru",
    area_code = 148L,
    item_prod = "Coconuts",
    item_prod_code = 249L,
    item_cbs = "Coconuts - Incl Copra",
    item_cbs_code = 2560L,
    live_anim = NA_character_,
    live_anim_code = NA_integer_,
    unit = "tonnes",
    value = c(NA, 100),
    source = "FAOSTAT_prod"
  )
  years <- tibble::tibble(year = c(1960L, 1961L))
  land <- tibble::tribble(
    ~year, ~area, ~area_code, ~Land_Use, ~Area_Mha,
    1960L, "Nauru", 148L, "c3ann", 0,
    1961L, "Nauru", 148L, "c3ann", 0,
    1960L, "Nauru", 148L, "pastr", 0,
    1961L, "Nauru", 148L, "pastr", 0
  )

  expect_warning(
    result <- whep:::.extend_historical(primary, years, land),
    "zero in every pre-1962 year"
  )

  # The warning is a diagnostic: no land is invented, so 1960 stays empty.
  expect_true(is.na(result$value[result$year == 1960L]))
})

test_that(".extend_historical stays quiet when LUH2 land is non-zero", {
  primary <- tibble::tibble(
    year = c(1960L, 1961L),
    area = "Spain",
    area_code = 203L,
    item_prod = "Wheat",
    item_prod_code = 15L,
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_integer_,
    unit = "tonnes",
    value = c(NA, 100),
    source = "FAOSTAT_prod"
  )
  years <- tibble::tibble(year = c(1960L, 1961L))
  land <- tibble::tribble(
    ~year, ~area, ~area_code, ~Land_Use, ~Area_Mha,
    1960L, "Spain", 203L, "c3ann", 9,
    1961L, "Spain", 203L, "c3ann", 10
  )

  expect_no_warning(whep:::.extend_historical(primary, years, land))
})

# -- Dissolved-federation LUH2 bridge (whep#408) -------------------------------

.make_csk_land <- function() {
  # LUH2 as it really is: Czechia and Slovakia have land, Czechoslovakia (area
  # 51) does not, because LUH2 is keyed on present-day ISO3.
  tibble::tribble(
    ~iso3c, ~area_code, ~area, ~year, ~Land_Use, ~Area_Mha,
    "CZE", 167L, "Czechia", 1960L, "c3ann", 2,
    "CZE", 167L, "Czechia", 1961L, "c3ann", 3,
    "SVK", 199L, "Slovakia", 1960L, "c3ann", 4,
    "SVK", 199L, "Slovakia", 1961L, "c3ann", 6
  )
}

.make_csk_production <- function() {
  tibble::tibble(
    year = c(1960L, 1961L),
    area = "Czechoslovakia",
    area_code = 51L,
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    unit = "tonnes",
    value = c(NA, 100),
    source = "FAOSTAT_prod"
  )
}

test_that(".federation_land_bridge maps a federation to its successors' ISO3", {
  bridge <- whep:::.federation_land_bridge(
    data.table::as.data.table(.make_csk_land())
  )

  csk <- bridge[bridge$area_code == 51L, ]
  expect_equal(sort(csk$iso3c), c("CZE", "SVK"))
  expect_equal(unique(csk$area), "Czechoslovakia")
})

test_that(".add_federation_land_rows is a no-op by default", {
  land <- .make_csk_land()

  expect_identical(
    whep:::.add_federation_land_rows(land, federation_land = "none"),
    land
  )
})

test_that(".add_federation_land_rows sums successor LUH2 land", {
  aug <- whep:::.add_federation_land_rows(
    .make_csk_land(),
    federation_land = "successor_union"
  ) |>
    suppressMessages()

  csk <- aug |>
    dplyr::filter(.data$area_code == 51L) |>
    dplyr::arrange(.data$year)

  # 1960: CZE 2 + SVK 4 = 6 Mha; 1961: 3 + 6 = 9 Mha.
  expect_equal(csk$Area_Mha, c(6, 9))
  expect_true(all(is.na(csk$iso3c)))
  # Successor rows themselves are untouched, so nothing double-counts upstream.
  expect_equal(
    aug$Area_Mha[aug$area_code == 167L & aug$year == 1961L],
    3
  )
})

test_that(".add_federation_land_rows leaves its input untouched", {
  # `.build_grassland()` reads the same LUH2 table straight from
  # `.read_production()`. If the bridge mutated it by reference, every
  # federation would gain a 1850-2023 grassland row that double-counts against
  # its successors' own rows.
  land <- data.table::as.data.table(.make_csk_land())
  before <- nrow(land)

  invisible(suppressMessages(
    whep:::.add_federation_land_rows(land, federation_land = "successor_union")
  ))

  expect_equal(nrow(land), before)
  expect_false(51L %in% land$area_code)
})

test_that(".add_federation_land_rows warns without the ISO3 column", {
  expect_warning(
    whep:::.add_federation_land_rows(
      .make_csk_land() |> dplyr::select(-"iso3c"),
      federation_land = "successor_union"
    ),
    "iso3c"
  )
})

test_that(".extend_historical back-casts a federation only when asked", {
  # This is whep#408: with the default the 1960 row stays NA, because
  # Czechoslovakia has no LUH2 land of its own to grow the proxy from.
  primary <- .make_csk_production()
  years <- tibble::tibble(year = c(1960L, 1961L))
  land <- .make_csk_land()

  status_quo <- whep:::.extend_historical(primary, years, land) |>
    suppressWarnings() |>
    dplyr::filter(.data$area_code == 51L, .data$year == 1960L)

  expect_true(all(is.na(status_quo$value)))

  bridged <- whep:::.extend_historical(
    primary,
    years,
    land,
    federation_land = "successor_union"
  ) |>
    suppressMessages() |>
    dplyr::filter(.data$area_code == 51L) |>
    dplyr::arrange(.data$year)

  # Cropland proxy grows 6 -> 9 Mha, so 1960 tonnes = 100 * 6 / 9.
  expect_equal(bridged$value, c(100 * 6 / 9, 100))
  expect_equal(bridged$source[bridged$year == 1960L], "LUH2_cropland")
})

test_that(".extend_historical stops warning once a federation is bridged", {
  primary <- .make_csk_production()
  years <- tibble::tibble(year = c(1960L, 1961L))
  land <- .make_csk_land()

  expect_warning(
    whep:::.extend_historical(primary, years, land),
    "no LUH2 land"
  )
  expect_no_warning(
    whep:::.extend_historical(
      primary,
      years,
      land,
      federation_land = "successor_union"
    ) |>
      suppressMessages()
  )
})

test_that("a historical land table does not swallow federation_land", {
  # whep#102: under the historical_polity land method the seam was handed a
  # ready-made land table, and `federation_land` was then silently ignored, so
  # a federation the historical table lacks stayed un-back-cast whatever the
  # caller asked for. Ruritania (99) is in the historical table; Czechoslovakia
  # (51) is not, and LUH2 reaches it only through its successors.
  primary <- dplyr::bind_rows(
    .make_csk_production(),
    .make_csk_production() |>
      dplyr::mutate(area = "Ruritania", area_code = 99L)
  )
  years <- tibble::tibble(year = c(1960L, 1961L))
  historical <- tibble::tibble(
    year = c(1960L, 1961L),
    area_code = 99L,
    Cropland = c(5, 10),
    Pasture = 0,
    agriland = c(5, 10)
  )
  run <- function(federation_land) {
    whep:::.extend_historical(
      primary,
      years,
      .make_csk_land(),
      federation_land = federation_land,
      land_wide = historical
    ) |>
      dplyr::filter(.data$year == 1960L, .data$unit == "tonnes") |>
      dplyr::arrange(.data$area_code)
  }

  expect_warning(none <- run("none"), "no LUH2 land")
  expect_true(is.na(none$value[none$area_code == 51L]))

  bridged <- run("successor_union") |> suppressMessages()
  # Czechoslovakia grows on CZE + SVK, 6 -> 9 Mha, and says so: its land is
  # LUH2 on present-day borders, not a historical polygon.
  csk <- bridged[bridged$area_code == 51L, ]
  expect_equal(csk$value, 100 * 6 / 9)
  expect_equal(csk$source, "LUH2_cropland")
  # A bucket the historical table covers keeps the historical table.
  rur <- bridged[bridged$area_code == 99L, ]
  expect_equal(rur$value, 50)
  expect_equal(rur$source, "LUH2_polity_cropland")
  expect_false(".land_label" %in% names(bridged))
})

test_that("build_primary_production rejects an unknown federation_land", {
  expect_error(
    build_primary_production(federation_land = "spatial_intersection"),
    class = "rlang_error"
  )
})

test_that(".prepare_historical_production normalizes generic historical rows", {
  historical <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit, ~value, ~source,
    1950L, 203L, "15.0", "tonnes", 100, "future_source",
    1950L, 203L, "15.0", "tonnes", 120, "historical_future_source",
    1800L, 203L, "15.0", "tonnes", 999, "future_source"
  )

  result <- whep:::.prepare_historical_production(
    historical,
    years = 1950:1951
  )

  expect_equal(nrow(result), 1L)
  expect_equal(result$year, 1950L)
  expect_equal(result$area, "Spain")
  expect_equal(result$item_prod, "Wheat")
  expect_equal(result$item_prod_code, "15")
  expect_equal(result$item_cbs_code, 2511L)
  expect_equal(result$unit, "tonnes")
  expect_equal(result$value, 110)
  expect_true(stringr::str_starts(result$source, "historical_"))
  # Prod-side item codes must be character to bind with the FAOSTAT pipeline
  # (primary_raw2). live_anim_code being integer broke build on real data.
  expect_type(result$item_prod_code, "character")
  expect_type(result$live_anim_code, "character")
})

test_that(".prepare_historical_production reports rows with no area", {
  # whep#1489: whep-polities publishes a polity with no FAOSTAT area
  # (Tanganyika 1922-1964, Algeria's Constantine department) with `area_code`
  # NA. Its territory belongs to an area WHEP models in its own right, so the
  # row must not reach bucket 999 -- and its absence must be reported, not
  # silent.
  historical <- tibble::tribble(
    ~year, ~area_code, ~polity_area_code, ~polity_code,        ~item_prod_code, ~unit,    ~value,
    1950L, 203L,       203L,              "ESP-1800-2025",     "15",            "tonnes", 100,
    1950L, NA,         NA,                "TAN-1922-1964",     "15",            "tonnes", 40,
    1950L, NA,         NA,                "DZA-CVD-1902-1919", "15",            "tonnes", 60,
    1800L, NA,         NA,                "TAN-1891-1920",     "15",            "tonnes", 7
  )

  historical$polity_code[1L] <- whep::add_polity_code(
    tibble::tibble(area_code = 203L, year = 1950L)
  )$polity_code

  expect_message(
    result <- whep:::.prepare_historical_production(
      historical,
      years = 1950L
    ),
    class = "whep_inform_historical_no_area"
  )

  expect_equal(result$area_code, 203L)
  expect_equal(result$value, 100)
  expect_false(999L %in% result$area_code)
})

test_that("no-area report names the polities and counts rows in scope", {
  historical <- tibble::tribble(
    ~year, ~area_code, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    1950L, NA,         "TAN-1922-1964", "15",            "tonnes", 40,
    1951L, NA,         "TAN-1922-1964", "15",            "tonnes", 41,
    1800L, NA,         "TAN-1891-1920", "15",            "tonnes", 7
  )

  msg <- testthat::capture_messages(
    whep:::.prepare_historical_production(historical, years = 1950:1951)
  ) |>
    paste(collapse = "")

  expect_match(msg, "2 harmonized historical rows", fixed = TRUE)
  expect_match(msg, "TAN-1922-1964", fixed = TRUE)
  expect_no_match(msg, "TAN-1891-1920", fixed = TRUE)
})

test_that("historical rows prefer area_code over a 999 polity_area_code", {
  # Before whep-polities#738 a small territory arrived with its own FAOSTAT
  # area in `area_code` and WHEP's FABIO bucket 999 in `polity_area_code`.
  # The area is what WHEP models (the Rest-of-World fold is off), so the row
  # must land on it, never on 999.
  historical <- tibble::tribble(
    ~year, ~area_code, ~polity_area_code, ~item_prod_code, ~unit,    ~value,
    1950L, 87L,        999L,              "15",            "tonnes", 5
  )

  result <- whep:::.prepare_historical_production(historical, years = 1950L)

  expect_equal(result$area_code, 87L)
})

test_that(".extend_historical uses historical rows as LUH2 anchors", {
  primary <- tibble::tibble(
    year = c(1950L, 1961L),
    area = "Spain",
    area_code = 203L,
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_integer_,
    unit = "tonnes",
    value = c(50, 100),
    source = c("historical_test", "FAOSTAT_prod")
  )
  years <- tibble::tibble(year = 1949:1961)
  land <- tibble::tibble(
    year = 1949:1961,
    area = "Spain",
    Land_Use = "c3ann",
    Area_Mha = 1
  )

  result <- whep:::.extend_historical(primary, years, land)

  observed <- result |>
    dplyr::filter(.data$year == 1950L, .data$unit == "tonnes")
  filled <- result |>
    dplyr::filter(.data$year == 1951L, .data$unit == "tonnes")

  expect_equal(observed$value, 50)
  expect_equal(observed$source, "historical_test")
  expect_equal(filled$source, "historical_LUH2_cropland")
  expect_false(is.na(filled$value))
})

test_that(".add_historical_yields preserves direct historical tonnes", {
  df <- tibble::tibble(
    year = 1950L,
    area = "Spain",
    area_code = 203L,
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    land_use = "Cropland",
    live_anim = NA_character_,
    live_anim_code = NA_integer_,
    unit = c("tonnes", "ha"),
    value = c(50, 10),
    source = "historical_test"
  )
  int_yields <- tibble::tibble(
    year = 1950L,
    area_code = 203L,
    item_prod_code = "15",
    yield = 999
  )

  result <- whep:::.add_historical_yields(df, int_yields)

  expect_equal(result$tonnes, 50)
  expect_equal(result$t_ha, 5)
})

test_that(".add_historical_yields back-casts each area code separately", {
  # Two reporting areas under ONE `area` label. That is not hypothetical:
  # `.unfold_rest_of_world()` promotes a Rest-of-World member's
  # `polity_area_code` but leaves `polity_name`, so every promoted member
  # carries its own code and the shared label "Rest of World" (whep#589).
  # Grouping the pre-1962 `t_ha` back-cast on the label puts both series in
  # one group with two rows per year, and the growth rates come out of a lag
  # between two different countries.
  shared <- function(area_code, tonnes_1961, ha) {
    tibble::tribble(
      ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~item_cbs, ~item_cbs_code, ~land_use, ~live_anim, ~live_anim_code, ~unit, ~value, ~source,
      1961L, "Rest of World", area_code, "Wheat", "15", "Wheat", 2511L, "cropland", NA_character_, NA_character_, "tonnes", tonnes_1961, "FAOSTAT_prod",
      1961L, "Rest of World", area_code, "Wheat", "15", "Wheat", 2511L, "cropland", NA_character_, NA_character_, "ha", ha, "FAOSTAT_prod",
      1960L, "Rest of World", area_code, "Wheat", "15", "Wheat", 2511L, "cropland", NA_character_, NA_character_, "tonnes", 0, "FAOSTAT_prod",
      1960L, "Rest of World", area_code, "Wheat", "15", "Wheat", 2511L, "cropland", NA_character_, NA_character_, "ha", ha, "FAOSTAT_prod"
    )
  }
  df <- dplyr::bind_rows(shared(8L, 6000, 100), shared(14L, 900, 30))
  int_yields <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~yield,
    1960L, 8L, "15", 2.0,
    1961L, 8L, "15", 2.5,
    1960L, 14L, "15", 1.0,
    1961L, 14L, "15", 4.0
  )

  result <- whep:::.add_historical_yields(df, int_yields) |>
    tibble::as_tibble() |>
    dplyr::filter(.data$year == 1960L) |>
    dplyr::arrange(.data$area_code)

  # Each area's own yield proxy: 100 * (60 * 2.0/2.5) and 30 * (30 * 1.0/4.0).
  expect_equal(result$tonnes, c(4800, 225))
  expect_equal(result$t_ha, c(48, 7.5))
})


# -- LUH2 land buckets ---------------------------------------------------------

test_that(".read_land_areas gives a bucket one area label", {
  # FAOSTAT bucket 206 sums two territories LUH2 reports separately, SDN and
  # SSD. The area bridge used to pair the bucket's code with each MEMBER's
  # name, so the bucket arrived at `.build_grassland()` as two rows sharing
  # `area_code` 206 -- and `.dedup_production()`, which keys on
  # (year, area_code, item_prod_code, unit) to choose between competing
  # sources, kept one and discarded the other territory's pasture.
  local_mocked_bindings(
    .read_input = function(name, years = NULL, year_col = NULL, ...) {
      data.table::as.data.table(
        tibble::tribble(
          ~ISO3, ~Year, ~Land_Use, ~Area_Mha, ~C_stock_Tg,
          "SDN", 2000L, "pastr", 20, 200,
          "SSD", 2000L, "pastr", 5, 50
        )
      )
    }
  )

  land <- whep:::.read_land_areas(years = 2000L)

  expect_equal(sort(unique(land$area_code)), 206L)
  expect_length(unique(land$area), 1L)
  expect_equal(unique(land$area), "Sudan (former)")

  grass <- whep:::.build_grassland(land)

  # One row per (year, area_code, item_prod_code), carrying the SUM. A second
  # row here is land that `.dedup_production()` would silently drop.
  expect_equal(nrow(grass), 1L)
  expect_equal(grass$value, 25e6)
})


test_that(".read_land_areas follows Sudan's herd key under the un-fold", {
  # Under whep.unfold_predecessor_bucket = "all" SDN maps to 206 (reports to
  # 2011) and 276 (live). The bridge kept 206 in every year, so north Sudan's
  # grassland sat on 206 while its herd moved to 276 from 2012 (#1414).
  withr::local_options(whep.unfold_predecessor_bucket = "all")
  local_mocked_bindings(
    .read_input = function(name, years = NULL, year_col = NULL, ...) {
      data.table::as.data.table(
        tibble::tribble(
          ~ISO3, ~Year, ~Land_Use, ~Area_Mha, ~C_stock_Tg,
          "SDN", 2010L, "pastr", 20, 200,
          "SDN", 2011L, "pastr", 20, 200,
          "SDN", 2012L, "pastr", 20, 200,
          "SDN", 2013L, "pastr", 20, 200,
          "SSD", 2012L, "pastr", 5, 50
        )
      )
    }
  )

  land <- suppressWarnings(whep:::.read_land_areas())
  sdn <- land[land$iso3c == "SDN", ]
  data.table::setorderv(sdn, "year")

  expect_equal(sdn$area_code, c(206L, 206L, 276L, 276L))
  expect_equal(land$area_code[land$iso3c == "SSD"], 277L)
  expect_equal(nrow(land), 5L)
})


# -- correct_tea_final ----------------------------------------------------------

test_that(".correct_tea_final leaves NA item_prod rows unchanged", {
  # #169: an unmapped item_prod_code leaves item_prod as NA. The equality
  # comparison then made that row's condition NA, and a conditional with an
  # NA condition blanks value to NA instead of leaving the row untouched.
  df <- tibble::tribble(
    ~year, ~item_prod, ~unit, ~value,
    2000L, NA_character_, "tonnes", 100,
    2000L, "Tea leaves", "tonnes", 200
  )

  result <- whep:::.correct_tea_final(df)

  testthat::expect_equal(result$value[is.na(result$item_prod)], 100)
  testthat::expect_equal(
    result$value[!is.na(result$item_prod) & result$item_prod == "Tea leaves"],
    200 / 4.37
  )
})


# -- rice unit convention ------------------------------------------------------

test_that(".fix_rice_milled_equiv converts paddy production only", {
  rate <- whep:::.rice_milled_extraction_rate()
  df <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code,
    ~item_cbs, ~item_cbs_code, ~live_anim, ~live_anim_code,
    ~unit, ~value, ~source,
    2000L, "China", 41L, "Rice", "27",
    "Rice and products", 2807L, NA, NA,
    "tonnes", 100, "FAOSTAT_prod",
    2000L, "China", 41L, "Rice", "27",
    "Rice and products", 2807L, NA, NA,
    "t_ha", 10, "imputed_yield:Global",
    2000L, "China", 41L, "Rice", "27",
    "Rice and products", 2807L, NA, NA,
    "ha", 20, "FAOSTAT_prod",
    2000L, "China", 41L, "Rice", "27",
    "Rice and products", 2807L, NA, NA,
    "tonnes", 80, "imputed_cbs_ratio",
    2000L, "China", 41L, "Rice", "27",
    "Rice and products", 2807L, NA, NA,
    "tonnes", 200, "historical_mitchell",
    2000L, "China", 41L, "Wheat", "15",
    "Wheat and products", 2511L, NA, NA,
    "tonnes", 50, "FAOSTAT_prod"
  )

  result <- whep:::.fix_rice_milled_equiv(df) |>
    dplyr::arrange(.data$item_prod_code, .data$unit, .data$source)

  rice <- result |>
    dplyr::filter(.data$item_prod_code == "27")

  testthat::expect_equal(
    rice$value[rice$unit == "tonnes" & rice$source == "FAOSTAT_prod"],
    100 * rate
  )
  testthat::expect_equal(
    rice$value[rice$unit == "t_ha"],
    10 * rate
  )
  testthat::expect_equal(
    rice$value[rice$unit == "ha"],
    20
  )
  testthat::expect_equal(
    rice$value[rice$source == "imputed_cbs_ratio"],
    80
  )
  # observed historical rice is paddy too and must be milled-converted
  testthat::expect_equal(
    rice$value[rice$source == "historical_mitchell"],
    200 * rate
  )
  testthat::expect_equal(
    result$value[result$item_prod_code == "15"],
    50
  )
})

test_that(".fix_rice_milled_equiv leaves NA item_cbs_code rows unchanged", {
  # #169: an unmapped item_prod_code leaves item_cbs_code as NA. The equality
  # comparison then made that row's condition NA, and a conditional with an
  # NA condition blanks value to NA instead of leaving the row untouched.
  df <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code,
    ~item_cbs, ~item_cbs_code, ~live_anim, ~live_anim_code,
    ~unit, ~value, ~source,
    2000L, "China", 41L, NA_character_, "27",
    NA_character_, NA_integer_, NA, NA,
    "tonnes", 100, "FAOSTAT_prod"
  )

  result <- whep:::.fix_rice_milled_equiv(df)

  testthat::expect_equal(result$value, 100)
})


# -- deduplication --------------------------------------------------------------

test_that(".dedup_production keeps highest-priority source", {
  duped <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code,
    ~item_cbs, ~item_cbs_code, ~live_anim, ~live_anim_code,
    ~unit, ~value, ~source,
    2000L, "Spain", 203L, "Wheat", 15L,
    "Wheat", 2511L, NA, NA, "t", 100, "imputed_yield",
    2000L, "Spain", 203L, "Wheat", 15L,
    "Wheat", 2511L, NA, NA, "t", 200, "FAOSTAT_prod",
    2000L, "Spain", 203L, "Wheat", 15L,
    "Wheat", 2511L, NA, NA, "ha", 10, "LUH2_cropland",
    2000L, "Spain", 203L, "Wheat", 15L,
    "Wheat", 2511L, NA, NA, "ha", 20, "EuropeAgriDB"
  )

  result <- whep:::.dedup_production(duped)
  expect_equal(nrow(result), 2L)

  tonnes_row <- result |>
    dplyr::filter(unit == "t")
  expect_equal(tonnes_row$source, "FAOSTAT_prod")
  expect_equal(tonnes_row$value, 200)

  ha_row <- result |>
    dplyr::filter(unit == "ha")
  expect_equal(ha_row$source, "EuropeAgriDB")
  expect_equal(ha_row$value, 20)
})

test_that(".dedup_production warns when a key repeats one source", {
  # Shape of whep#633: FAOSTAT bucket 206 arrived as two rows, one per
  # territory, under one `area_code`. They are addends, not competing
  # measurements, and dedup keeps one -- silently, until whep#650.
  addends <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code,
    ~unit, ~value, ~source,
    2000L, "Sudan (former)", 206L, "Grassland", 3001L,
    "ha", 20e6, "LUH2_grassland",
    2000L, "Sudan (former)", 206L, "Grassland", 3001L,
    "ha", 5e6, "LUH2_grassland"
  )

  expect_warning(
    result <- whep:::.dedup_production(addends),
    "same"
  )
  # Arbitration itself is unchanged: one row survives, nothing is summed.
  expect_equal(nrow(result), 1L)

  # The report names the key and the mass dedup discards.
  collided <- whep:::.same_source_collisions(
    data.table::as.data.table(addends),
    c("year", "area_code", "item_prod_code", "unit")
  )
  expect_equal(nrow(collided), 1L)
  expect_equal(collided$rows, 2L)
  expect_equal(collided$dropped, 5e6)
})

test_that(".dedup_production is silent for competing sources", {
  competing <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code,
    ~unit, ~value, ~source,
    2000L, "Spain", 203L, "Wheat", 15L, "t", 100, "imputed_yield",
    2000L, "Spain", 203L, "Wheat", 15L, "t", 200, "FAOSTAT_prod"
  )

  expect_no_warning(whep:::.dedup_production(competing))
  # Empty input must not warn either.
  expect_no_warning(whep:::.dedup_production(competing[0L, ]))
})

test_that(".dedup_production does not flag an aggregate and its members", {
  # FAOSTAT reports China both as aggregate 351 and as components 41/96/128/214
  # (the double-count of whep's harmonization notes). Those are distinct
  # `area_code`s, so they never collide on one dedup key and must not be
  # reported as same-source duplicates -- and dedup must keep all five rows.
  china <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code,
    ~unit, ~value, ~source,
    2000L, "China", 351L, "Wheat", 15L, "t", 100, "FAOSTAT_prod",
    2000L, "China, mainland", 41L, "Wheat", 15L, "t", 90, "FAOSTAT_prod",
    2000L, "China, Taiwan", 214L, "Wheat", 15L, "t", 5, "FAOSTAT_prod",
    2000L, "China, Hong Kong", 96L, "Wheat", 15L, "t", 3, "FAOSTAT_prod",
    2000L, "China, Macao", 128L, "Wheat", 15L, "t", 2, "FAOSTAT_prod"
  )

  expect_no_warning(result <- whep:::.dedup_production(china))
  expect_equal(nrow(result), 5L)
  expect_equal(sum(result$value), 200)
})

test_that("whep.warn_prod_dupes = FALSE silences the duplicate report", {
  addends <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code,
    ~unit, ~value, ~source,
    2000L, "Sudan (former)", 206L, "Grassland", 3001L,
    "ha", 20e6, "LUH2_grassland",
    2000L, "Sudan (former)", 206L, "Grassland", 3001L,
    "ha", 5e6, "LUH2_grassland"
  )

  withr::with_options(
    list(whep.warn_prod_dupes = FALSE),
    expect_no_warning(whep:::.dedup_production(addends))
  )
})

test_that(".show_prod_duplicates flags a repeated source", {
  addends <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code,
    ~unit, ~value, ~source,
    2000L, "Sudan (former)", 206L, "Grassland", 3001L,
    "ha", 20e6, "LUH2_grassland",
    2000L, "Sudan (former)", 206L, "Grassland", 3001L,
    "ha", 5e6, "LUH2_grassland"
  )

  msgs <- testthat::capture_messages(
    suppressWarnings(whep:::.show_prod_duplicates(addends))
  )
  expect_true(any(stringr::str_detect(msgs, "repeat a single")))
})

test_that(".show_prod_duplicates returns wide format of competing sources", {
  duped <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code,
    ~item_cbs, ~item_cbs_code, ~live_anim, ~live_anim_code,
    ~unit, ~value, ~source,
    2000L, "Spain", 203L, "Wheat", 15L,
    "Wheat", 2511L, NA, NA, "t", 100, "imputed_yield",
    2000L, "Spain", 203L, "Wheat", 15L,
    "Wheat", 2511L, NA, NA, "t", 200, "FAOSTAT_prod",
    2000L, "Spain", 203L, "Maize", 56L,
    "Maize", 2514L, NA, NA, "t", 50, "FAOSTAT_prod"
  )

  result <- whep:::.show_prod_duplicates(duped)
  # Only the duplicated key (Wheat/t) should appear
  expect_equal(nrow(result), 1L)
  # Columns should include the two competing sources
  expect_true("FAOSTAT_prod" %in% names(result))
  expect_true("imputed_yield" %in% names(result))
  # FAOSTAT_prod column first because it has higher priority
  src_cols <- setdiff(
    names(result),
    c("year", "area_code", "item_prod_code", "unit")
  )
  expect_equal(src_cols[1], "FAOSTAT_prod")
})

test_that("QC flags reflect post-dedup values, not competing sources", {
  # Two sources disagree by >10x on 2001; FAOSTAT_prod is a smooth series.
  competing <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~unit, ~value, ~source,
    2000L, "Spain", 203L, "Wheat", 15L, "tonnes", 5000, "FAOSTAT_prod",
    2001L, "Spain", 203L, "Wheat", 15L, "tonnes", 5500, "FAOSTAT_prod",
    2002L, "Spain", 203L, "Wheat", 15L, "tonnes", 6000, "FAOSTAT_prod",
    2001L, "Spain", 203L, "Wheat", 15L, "tonnes", 100000, "imputed_yield"
  )

  # QC after dedup: the competing imputed_yield value for 2001 is discarded,
  # leaving a smooth single-source series with no spike.
  qc_after <- competing |>
    whep:::.dedup_production() |>
    whep:::.qc_production()
  expect_false(
    any(stringr::str_detect(qc_after$qc_flag, "spike"), na.rm = TRUE)
  )

  # Regression guard: QC before dedup compares the two 2001 sources and
  # raises a spurious spike flag.
  qc_before <- whep:::.qc_production(competing)
  expect_true(
    any(stringr::str_detect(qc_before$qc_flag, "spike"), na.rm = TRUE)
  )
})

test_that("build_primary_production output has no duplicate keys", {
  result <- whep::build_primary_production(example = TRUE)
  keys <- dplyr::select(
    result,
    year,
    polity_code,
    item_prod_code,
    unit
  )
  expect_equal(nrow(keys), nrow(dplyr::distinct(keys)))
})

# -- .split_stock_share ---------------------------------------------------------

test_that(".split_stock_share splits proportionally when both sub-items have data", {
  data <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~value, ~value_st,
    2000, 1L, "866", 100, 30,
    2000, 1L, "866", 100, 70
  )

  result <- .split_stock_share(data)

  # value is the same unsplit QCL total repeated on every row of the group
  # (from the earlier inner_join fan-out), so the group's real total is 100,
  # not sum(data$value).
  expect_equal(result$value_comb, c(30, 70))
  expect_equal(sum(result$value_comb), 100)
})

test_that(".split_stock_share does not double-count when one sub-item is entirely NA", {
  # Regression for #144: previously sum(value_st) had no na.rm, so a single
  # NA sub-item made the whole group's share NA, and BOTH sub-rows fell back
  # to the full unsplit `value` -- doubling the country's herd count.
  data <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~value, ~value_st,
    2000, 1L, "866", 100, NA_real_,
    2000, 1L, "866", 100, 40
  )

  result <- .split_stock_share(data)

  # The NA sub-item gets 0 (no data to justify any share); the sub-item with
  # data absorbs the rest. Total heads must equal the original unsplit value.
  expect_equal(result$value_comb, c(0, 100))
  expect_equal(sum(result$value_comb), 100)
})

test_that(".split_stock_share splits equally when every sub-item is NA", {
  # If no sub-item has any data at all, an equal split (rather than giving
  # every sub-item the full total) is the only way to keep the total heads
  # conserved without an arbitrary preference for one sub-item.
  data <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~value, ~value_st,
    2000, 1L, "866", 90, NA_real_,
    2000, 1L, "866", 90, NA_real_,
    2000, 1L, "866", 90, NA_real_
  )

  result <- .split_stock_share(data)

  expect_equal(result$value_comb, rep(30, 3))
  expect_equal(sum(result$value_comb), 90)
})

test_that(".split_stock_share keeps the full value for a single-item group", {
  # A parent item_prod_code with only one mapped sub-item (no real dairy/
  # non-dairy-style split) should always receive the whole unsplit value,
  # whether or not it happens to have its own value_st.
  with_data <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~value, ~value_st,
    2000, 1L, "976", 50, 12
  )
  without_data <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~value, ~value_st,
    2000, 1L, "976", 50, NA_real_
  )

  expect_equal(.split_stock_share(with_data)$value_comb, 50)
  expect_equal(.split_stock_share(without_data)$value_comb, 50)
})

test_that(".split_stock_share keeps groups (year, area_code, item_prod_code) independent", {
  data <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~value, ~value_st,
    2000, 1L, "866", 100, NA_real_,
    2000, 1L, "866", 100, 60,
    2000, 2L, "866", 200, 10,
    2000, 2L, "866", 200, 30
  )

  result <- .split_stock_share(data)

  expect_equal(result$value_comb, c(0, 100, 50, 150))
})

test_that(".carry_forward_shares extends shares to QCL's latest years", {
  # Shares from the emissions pin lag QCL by 1-2 years: here they stop at
  # 2021 while slaughter data (target_years) runs to 2023.
  # `area` carries the reporting territory: one `area_code` can hold two of
  # them, so it is part of the share key. See
  # test_stock_share_territory_key.R.
  shares <- tibble::tribble(
    ~year, ~area_code, ~area, ~Item_Code, ~item_cbs_code, ~share,
    2020L, 203L, "Spain", 866L, 867L, 0.4,
    2020L, 203L, "Spain", 866L, 868L, 0.6,
    2021L, 203L, "Spain", 866L, 867L, 0.3,
    2021L, 203L, "Spain", 866L, 868L, 0.7
  )
  target_years <- 2020:2023

  result <- whep:::.carry_forward_shares(shares, target_years)

  # Every target year is covered for both split sub-items.
  expect_equal(sort(unique(result$year)), 2020:2023)
  expect_equal(nrow(result), 8L)

  # Latest known share (2021) is carried forward to 2022 and 2023.
  latest <- result |>
    dplyr::filter(year %in% c(2022L, 2023L)) |>
    dplyr::arrange(year, item_cbs_code)
  expect_equal(latest$share, c(0.3, 0.7, 0.3, 0.7))

  # Shares still sum to 1 within each (year, area_code, Item_Code).
  sums <- result |>
    dplyr::summarise(
      total = sum(share),
      .by = c(year, area_code, Item_Code)
    )
  expect_equal(sums$total, rep(1, 4))
})

test_that(".read_land_areas separates LUH2's own sentinel from real territories", {
  # The old single warning said "LUH2 ISO3 codes not found in
  # polity_area_crosswalk, dropping: BLM, ALA, -99, SXM, JEY, GGY, and IMN",
  # which reported two unrelated facts as one and was wrong about six of the
  # seven. Measured over the whole pin, 1850-2022:
  #
  #   -99, LUH2's own unassigned marker   8,620 Mha   0.358% of all LUH2 area
  #   the six real territories                19 Mha   0.0008%
  #
  # So 459 parts in 460 of what looked like lost coverage is land the source
  # itself attributes to no country. The six -- Jersey, Guernsey, Isle of Man,
  # Saint-Barthelemy, Aland, Sint Maarten -- ARE in the crosswalk under their
  # sovereign's polity; what they lack is a FAOSTAT area code. Both halves stay
  # dropped, which is whep#407's question, not this one's.
  local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::data.table(
        ISO3 = c("ESP", "-99", "JEY"),
        Year = 2000L,
        Land_Use = "c3ann",
        Area_Mha = c(10, 8620, 0.01)
      )
    }
  )

  warn <- suppressMessages(
    tryCatch(whep:::.read_land_areas(years = 2000L), warning = function(w) w)
  )
  expect_s3_class(warn, "condition")
  expect_match(conditionMessage(warn), "no FAOSTAT area code")
  expect_match(conditionMessage(warn), "JEY")
  # The sentinel must NOT appear in the warning: it is not a coverage gap.
  expect_false(grepl("-99", conditionMessage(warn), fixed = TRUE))

  msgs <- suppressWarnings(
    testthat::capture_messages(whep:::.read_land_areas(years = 2000L))
  )
  expect_true(any(grepl("-99", msgs, fixed = TRUE)))
  expect_true(any(grepl("no country assignment", msgs)))
})

test_that(".fodder_crop_liv reuses a table that already spans the fodder years", {
  # The fodder chain interpolates along the year axis, so it needs yield_dm at
  # every year the fodder sources cover (#623). A full-range build already holds
  # those years, and must not pay for a second read.
  i_fodder <- tibble::tribble(
    ~year, ~value,
    1961L, 1,
    2013L, 2
  )
  spanning <- tibble::tribble(
    ~year, ~unit, ~value,
    1961L, "ha", 10,
    2020L, "ha", 20
  )

  expect_identical(
    whep:::.fodder_crop_liv(spanning, i_fodder),
    spanning
  )
})

test_that(".fodder_crop_liv ignores NA years when comparing spans", {
  i_fodder <- tibble::tribble(
    ~year, ~value,
    1961L, 1,
    NA_integer_, 2,
    2013L, 3
  )
  spanning <- tibble::tribble(
    ~year, ~unit, ~value,
    1960L, "ha", 10,
    NA_integer_, "ha", 15,
    2014L, "ha", 20
  )

  expect_identical(
    whep:::.fodder_crop_liv(spanning, i_fodder),
    spanning
  )
})

# -- Year-scoped yield chain (whep#834) ----------------------------------------

test_that("a scoped build ships the full-range yield for a shared year", {
  # whep#834: the shared t_LU and t_head rows of a 2010 build differed from
  # the full-range build by up to 79%, because the yield chain only saw
  # 2007-2013 and its fills reach anchors decades away.
  full <- .run_stubbed_read_production(1850, 2023)
  scoped <- .run_stubbed_read_production(2010, 2010)

  expect_equal(unique(scoped$out$year), 2010L)
  expect_equal(
    scoped$out$yield_c,
    full$out |> dplyr::filter(year == 2010L) |> dplyr::pull(yield_c)
  )
  # 1995 -> 2020 is 1 -> 4 over 25 years; 2010 sits 15 years in.
  expect_equal(scoped$out$yield_c, 1 + 3 * 15 / 25)
})

test_that("a scoped build reads the yield chain over the full-range span", {
  seen <- .run_stubbed_read_production(2010, 2010)$seen

  expect_equal(seen$cbs_chain, 1850L:2023L)
  expect_equal(seen$cbs_elements, "production")
  expect_equal(seen$fao, 1850L:2023L)
  expect_equal(seen$fodder, 1850L:2023L)
  expect_equal(seen$stocks, 1850L:2023L)
  # Only the chain widens: what leaves it is back on the read window
  # (2010 plus the +-3 margin), and slaughter counts stay scoped.
  expect_equal(seen$assembled, 2007L:2013L)
  expect_equal(seen$stocks_assembled, 2007L:2013L)
  expect_equal(seen$slaughter, 2007L:2013L)
})

test_that("a scoped build hands the CBS only its own window of extracts", {
  scoped <- .run_stubbed_read_production(2010, 2010)
  extracts <- attr(scoped$out, ".cb_extracts")

  expect_equal(scoped$seen$cbs_window, 2007L:2013L)
  expect_equal(sort(unique(extracts$fbs_new$year)), 2007L:2013L)
})

test_that("a full-range build reads the CBS once, with every element", {
  seen <- .run_stubbed_read_production(1850, 2023)$seen

  expect_equal(seen$cbs_window, 1850L:2023L)
  expect_null(seen$cbs_chain)
})

test_that(".yield_chain_years is the default span for any window inside it", {
  expect_identical(whep:::.yield_chain_years(1850, 2023), 1850L:2023L)
  expect_identical(whep:::.yield_chain_years(2010, 2010), 1850L:2023L)
  expect_identical(whep:::.yield_chain_years(1900, 1950), 1850L:2023L)
  # A request outside the default span still reads what it asks for.
  expect_identical(whep:::.yield_chain_years(1800, 2025), 1800L:2025L)
})

test_that(".trim_yield_chain passes a full-range table through untouched", {
  df <- tibble::tibble(year = c(2009L, 2010L, 2011L), value = 1:3)

  expect_identical(whep:::.trim_yield_chain(df, 1850L:2023L, 1850L:2023L), df)

  trimmed <- whep:::.trim_yield_chain(df, 1850L:2023L, 2010L)
  expect_s3_class(trimmed, "tbl_df")
  expect_equal(trimmed$year, 2010L)
})

test_that(".split_stock_share keys on the code, so a shared label cannot dilute", {
  # THE #589 REGRESSION, in one fixture.
  #
  # `.unfold_rest_of_world()` promotes `polity_area_code` but leaves
  # `polity_code`/`polity_name` alone, so every promoted Rest-of-World member
  # comes out of `.aggregate_to_polities()` with its own `area_code` and the
  # SHARED label "Rest of World". Grouped by `area`, all 13 reporting members
  # landed in one group, `sum(value_st)` summed across all of them, and each
  # member's share collapsed to roughly 1/13 of its own stock.
  #
  # Measured before this fix: Syria's 2000 livestock came to 3,408,857 head
  # against 38,048,415 after, and the published values carried fractional
  # animals (1227745.45) -- the signature of a share that should have been 1.
  # `slaughtered_heads` was unaffected throughout, because it never passes
  # through this splitter, which is what made the defect look like a unit bug.
  #
  # Two areas, same label, one parent item: if the grouping keys on the label
  # each gets half its own value; on the code each keeps all of it.
  data <- tibble::tribble(
    ~year, ~area_code, ~area, ~item_prod_code, ~value, ~value_st,
    2000, 212L, "Rest of World", "976", 100, 40,
    2000, 64L, "Rest of World", "976", 60, 60
  )

  result <- .split_stock_share(data)

  expect_equal(result$value_comb, c(100, 60))
  expect_equal(sum(result$value_comb), 160)
  # Whole numbers: a single-member group has share 1, never 1/n.
  expect_equal(result$value_comb, round(result$value_comb))
})

test_that(".assemble_production_raw renames the live-animal units", {
  # The livestock branch turns the yield units into the head/LU counts the
  # published table carries. Pinned because whep#850 rewrote the rename off
  # the deprecated dplyr::case_match(): a wrong label here would put animal
  # counts under a mass unit.
  yield_all <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~live_anim,
    ~live_anim_code, ~unit, ~source, ~fu2, ~t2, ~yield,
    # Duplicate key pair the summarise() averages: 4 and 6 -> 5.
    2010L, "Spain", 203L, "Milk", "951", "Cattle", "866", "t_LU", "FAO",
    4, 8, 2,
    2010L, "Spain", 203L, "Milk", "951", "Cattle", "866", "t_LU", "FAO",
    6, 12, 2,
    2010L, "Spain", 203L, "Eggs", "1062", "Hens", "1057", "t_head", "FAO",
    3, 9, 3,
    # A crop row the livestock filter must not pick up.
    2010L, "Spain", 203L, "Wheat", "15", NA, NA, "t_ha", "FAO", 10, 20, 2
  ) |>
    # The tonnage was reported, so the imputed `t2` is the reported `t`.
    dplyr::mutate(t = t2)

  result <- suppressMessages(.assemble_production_raw(yield_all))
  live <- result |>
    dplyr::filter(unit %in% c("LU", "heads"))

  expect_setequal(live$unit, c("LU", "heads"))
  expect_equal(live$value[live$unit == "LU"], 5)
  expect_equal(live$value[live$unit == "heads"], 3)
  # Exactly one count row per (area, unit) pair present, and the rename is
  # confined to that branch: the yield rows keep their own t_ units.
  expect_equal(nrow(live), 2L)
  expect_setequal(
    result$unit,
    c("ha", "tonnes", "t_ha", "t_LU", "t_head", "LU", "heads")
  )
})


test_that("a stock takes its source from a product with reported tonnage", {
  # Cattle meat's tonnage is missing and was imputed; milk's was reported.
  # Only milk speaks for the stock: the imputed row must neither lend it the
  # imputation's label because it sorts first nor pull its count into the
  # mean -- its `fu` can be another area label's copy of the herd
  # (whep#1436).
  yield_all <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~live_anim,
    ~live_anim_code, ~unit, ~source, ~t, ~fu2, ~t2, ~yield,
    2010L, "Spain", 203L, "Meat, cattle", "867", "Cattle", "866", "t_LU",
    "imputed_yield", NA, 9, 10, 2,
    2010L, "Spain", 203L, "Milk", "951", "Cattle", "866", "t_LU",
    "FAOSTAT_prod", 15, 5, 15, 3
  )

  result <- suppressMessages(.assemble_production_raw(yield_all))
  stock <- result |> dplyr::filter(unit == "LU")

  expect_equal(stock$value, 5)
  expect_equal(stock$source, "FAOSTAT_prod")
})

test_that(".assemble_production_raw refuses a frame with no reported tonnage", {
  # Without `t` there is no telling a reported product from an imputed one,
  # and `t` would silently resolve to `base::t()`.
  yield_all <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~live_anim,
    ~live_anim_code, ~unit, ~source, ~fu2, ~t2, ~yield,
    2010L, "Spain", 203L, "Milk", "951", "Cattle", "866", "t_LU",
    "FAOSTAT_prod", 5, 15, 3
  )

  expect_error(
    suppressMessages(whep:::.assemble_production_raw(yield_all)),
    "reported tonnage"
  )
})

# -- calculate_raw_yields source provenance ------------------------------------

test_that(".calculate_raw_yields keeps a reconstructed fodder source (#937)", {
  # Temporary grassland (production item 996, CBS 3002) is in neither FAOSTAT
  # production pin: its hectares come from EU AgriDB and its tonnage from the
  # EU AgriDB nitrogen yield or a dry-matter estimate. The yield dcast used to
  # drop `source`, and `.impute_missing_values()` then re-derived it from the
  # presence of a tonnage, so every such row read as `"FAOSTAT_prod"`.
  primary_raw <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~unit, ~value,
    2019L, "Spain", 203L, "Temporary grassland", "996", "ha", 287690,
    2019L, "Spain", 203L, "Temporary grassland", "996", "t", 4e6,
    2019L, "Spain", 203L, "Wheat", "15", "ha", 1e6,
    2019L, "Spain", 203L, "Wheat", "15", "t", 5e6
  ) |>
    dplyr::mutate(
      source = c("EuropeAgriDB", "EuropeAgriDB", "FAOSTAT_prod", "FAOSTAT_prod")
    )

  result <- whep:::.calculate_raw_yields(primary_raw, whep::items_prod_full)

  expect_true("source" %in% names(result))
  # `tidyr::complete()` at the end of the helper also emits an empty carcass
  # row per key, so the rows carrying the hectares are the ones to read.
  expect_equal(
    result |>
      dplyr::filter(item_prod_code == "996", unit == "t_ha", !is.na(fu)) |>
      dplyr::pull(source),
    "EuropeAgriDB"
  )
  expect_equal(
    result |>
      dplyr::filter(item_prod_code == "15", unit == "t_ha", !is.na(fu)) |>
      dplyr::pull(source),
    "FAOSTAT_prod"
  )
})

test_that(".deduplicate_doubles keeps the original of a double key (#937)", {
  # Both copies of a double-product key carry a source now that the yield table
  # keeps one, so the copy to drop is named by `.double_combined`, not inferred
  # from a missing source. Inferring it dropped item 328 (seed cotton), 254 (oil
  # palm fruit) and 310 outright -- 9114 rows of a 2001-2023 build.
  df <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~unit, ~t,
    2019L, "Egypt", 59L, "Seed cotton", "328", "t_ha", 5e5,
    2019L, "Egypt", 59L, "Seed cotton", "328", "t_ha", 5e5
  ) |>
    dplyr::mutate(
      source = c("FAOSTAT_prod", "Estimated"),
      .double_combined = c(FALSE, TRUE)
    )

  result <- whep:::.deduplicate_doubles(df)

  expect_equal(nrow(result), 1L)
  expect_equal(result$source, "FAOSTAT_prod")
})

test_that(".best_source_by_key ranks a key's competing sources (#937)", {
  # One key's hectares and tonnage can come from different sources; the better
  # ranked one wins, the same arbitration `.dedup_production()` applies.
  crop_dt <- data.table::data.table(
    year = 2019L,
    area = "Spain",
    area_code = 203L,
    item_prod = "Temporary grassland",
    item_prod_code = "996",
    unit = c("ha", "t"),
    value = c(287690, 4e6),
    source = c("EuropeAgriDB", "DM_yield_estimate")
  )

  expect_equal(whep:::.best_source_by_key(crop_dt)$source, "EuropeAgriDB")

  crop_dt[, source := NA_character_]
  expect_equal(nrow(whep:::.best_source_by_key(crop_dt)), 0L)
})


# -- fao_flag provenance (whep#1044) -------------------------------------------

.make_flagged_primary_raw <- function() {
  tibble::tribble(
    ~year, ~area,   ~area_code, ~item_prod, ~item_prod_code, ~unit, ~value, ~source,        ~fao_flag,
    2019L, "Spain", 203L,       "Wheat",    "15",            "ha",  1e6,    "FAOSTAT_prod", "A",
    2019L, "Spain", 203L,       "Wheat",    "15",            "t",   5e6,    "FAOSTAT_prod", "E"
  )
}

.empty_fao_liv_all <- function() {
  tibble::tibble(
    year = integer(),
    area = character(),
    area_code = integer(),
    item_prod = character(),
    item_prod_code = character(),
    unit = character(),
    value = double(),
    source = character()
  )
}

test_that(".combine_primary_raw folds the FAOSTAT flag over its sum", {
  # Without this fold, the flag never leaves the FAOSTAT read, and the
  # end-of-pipeline select in build_primary_production picks up a column that
  # is never there -- whep#1044. The fold rule is whep#581's: the sum of an
  # official tonnage and a reconstructed one is not itself official.
  agreeing <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_prod, ~item_prod_code, ~unit, ~value, ~source,        ~fao_flag,
    2019L, "Spain", 203L,       "Wheat",    "15",            "t",   3e6,    "FAOSTAT_prod", "A",
    2019L, "Spain", 203L,       "Wheat",    "15",            "t",   2e6,    "EuropeAgriDB", "A"
  )
  disagreeing <- agreeing |>
    dplyr::mutate(fao_flag = c("A", "E"))

  kept <- whep:::.combine_primary_raw(agreeing, .empty_fao_liv_all())
  dropped <- whep:::.combine_primary_raw(disagreeing, .empty_fao_liv_all())

  expect_equal(kept$value, 5e6)
  expect_equal(kept$fao_flag, "A")
  expect_equal(dropped$value, 5e6)
  expect_true(is.na(dropped$fao_flag))
})

test_that(".combine_primary_raw does not credit an unflagged part's share", {
  # The case this function's own comment names: a FAOSTAT tonnage bound to a
  # reconstructed one (no FAOSTAT flag) is not "official" because one half
  # of it was. The fold used to skip the `NA` and keep "A" (whep#1044).
  mixed <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_prod, ~item_prod_code, ~unit, ~value, ~source,        ~fao_flag,
    2019L, "Spain", 203L,       "Wheat",    "15",            "t",   3e6,    "FAOSTAT_prod", "A",
    2019L, "Spain", 203L,       "Wheat",    "15",            "t",   2e6,    "EuropeAgriDB", NA
  )

  result <- whep:::.combine_primary_raw(mixed, .empty_fao_liv_all())

  expect_equal(result$value, 5e6)
  expect_true(is.na(result$fao_flag))
})

test_that(".combine_primary_raw emits fao_flag with no flag anywhere", {
  # One stable shape, so the steps downstream can assume the column and the
  # final select can demand it with `all_of()`.
  result <- .make_flagged_primary_raw() |>
    dplyr::select(-fao_flag) |>
    whep:::.combine_primary_raw(.empty_fao_liv_all())

  expect_true("fao_flag" %in% names(result))
  expect_true(all(is.na(result$fao_flag)))
  expect_equal(nrow(result), 2L)
})

test_that(".calculate_raw_yields keeps one flag per unit, not per key", {
  # FAOSTAT flags "Area harvested" and "Production" as separate observations
  # and they disagree, so the yield dcast has to pivot the flag the way it
  # pivots the value. A single flag for the pair would credit the tonnage's
  # provenance to the hectarage or the other way round.
  result <- whep:::.calculate_raw_yields(
    .make_flagged_primary_raw(),
    whep::items_prod_full
  )
  row <- result |>
    dplyr::filter(item_prod_code == "15", unit == "t_ha", !is.na(fu))

  expect_equal(row$flag_fu, "A")
  expect_equal(row$flag_t, "E")
})

test_that(".calculate_raw_yields drops the flag of a discarded zero", {
  # A reported zero is nulled here and `.impute_missing_values()` replaces it,
  # so keeping its flag would stamp a FAOSTAT observation status on WHEP's own
  # estimate.
  result <- .make_flagged_primary_raw() |>
    dplyr::mutate(value = c(1e6, 0)) |>
    whep:::.calculate_raw_yields(whep::items_prod_full)
  row <- result |>
    dplyr::filter(item_prod_code == "15", unit == "t_ha", !is.na(fu))

  expect_equal(row$flag_fu, "A")
  expect_true(is.na(row$t))
  expect_true(is.na(row$flag_t))
})

test_that(".calculate_raw_yields works with no flag column at all", {
  result <- .make_flagged_primary_raw() |>
    dplyr::select(-fao_flag) |>
    whep:::.calculate_raw_yields(whep::items_prod_full)

  expect_true(all(c("flag_t", "flag_fu") %in% names(result)))
  expect_true(all(is.na(result$flag_t)))
  expect_true(all(is.na(result$flag_fu)))
})

test_that(".impute_missing_values drops the flag of a replaced value", {
  # The load-bearing guarantee: `t2` is `t` exactly when `t` is present, and
  # `fu2` is `fu` on the same terms, so each flag is valid on precisely the
  # rows where its own number survived.
  df <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_prod, ~item_prod_code, ~item_cbs,             ~item_cbs_code, ~live_anim,    ~live_anim_code, ~unit,    ~group,               ~t,  ~fu, ~yield_c, ~yield_glo, ~t_cbs, ~prod_cbs_ratio, ~sumprod_cbs_ratio, ~source,        ~Multi_type,   ~source_yield_c, ~flag_t, ~flag_fu,
    2019L, "Spain", 203L,       "Wheat",    "15",            "Wheat and products",  2511L,          NA_character_, NA_character_,   "t_head", "Livestock products", 5e6, 1e6, 5,        5,          5e6,    1,               1,                  "FAOSTAT_prod", NA_character_, "Original",      "A",     "E",
    2019L, "Spain", 203L,       "Barley",   "44",            "Barley and products", 2513L,          NA_character_, NA_character_,   "t_head", "Livestock products", NA,  1e6, 5,        5,          5e6,    1,               1,                  NA_character_,  NA_character_, "Original",      "A",     "E"
  )

  result <- whep:::.impute_missing_values(df)

  reported <- result |> dplyr::filter(item_prod_code == "15")
  imputed <- result |> dplyr::filter(item_prod_code == "44")

  expect_equal(reported$flag_t, "A")
  expect_equal(reported$flag_fu, "E")
  # The tonnage was reconstructed as fu * yield, so its flag goes with the
  # number it replaced; the hectarage is untouched and keeps its own.
  expect_true(is.na(imputed$flag_t))
  expect_equal(imputed$flag_fu, "E")
})

test_that(".assemble_production_raw sends each flag to its own unit", {
  # The `ha` row is the hectarage, the `t` row is the tonnage, and WHEP's
  # yield is neither -- it is a ratio of the two, so FAOSTAT's flag for either
  # input is not a statement about it.
  yield_all <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_prod, ~item_prod_code, ~live_anim,    ~live_anim_code, ~unit,  ~source,        ~fu2, ~t2, ~yield, ~flag_fu, ~flag_t,
    2019L, "Spain", 203L,       "Wheat",    "15",            NA_character_, NA_character_,   "t_ha", "FAOSTAT_prod", 1e6,  5e6, 5,      "A",      "E"
  ) |>
    # The tonnage was reported, so the imputed `t2` is the reported `t`.
    dplyr::mutate(t = t2)

  result <- suppressMessages(whep:::.assemble_production_raw(yield_all))
  flag_of <- function(u) {
    result |> dplyr::filter(unit == u) |> dplyr::pull(fao_flag)
  }

  expect_true("fao_flag" %in% names(result))
  expect_equal(flag_of("ha"), "A")
  expect_equal(flag_of("tonnes"), "E")
  expect_true(is.na(flag_of("t_ha")))
})

test_that("the parked flag lookup re-joins each flag on its own unit", {
  # `.add_historical_yields()` and `.finalise_primary()` take the values wide
  # and back again, which a character passenger cannot cross without becoming
  # an id column of the pivot. The flags are parked and re-joined instead, so
  # the round trip has to land each flag back on the unit it describes.
  long <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_prod, ~item_prod_code, ~item_cbs,            ~item_cbs_code, ~live_anim,    ~live_anim_code, ~unit,    ~value, ~fao_flag,
    2019L, "Spain", 203L,       "Wheat",    "15",            "Wheat and products", 2511L,          NA_character_, NA_character_,   "ha",     1e6,    "A",
    2019L, "Spain", 203L,       "Wheat",    "15",            "Wheat and products", 2511L,          NA_character_, NA_character_,   "tonnes", 5e6,    "E"
  )
  lookup <- whep:::.production_flag_lookup(long)

  # The same rows with `unit` as the factor `.finalise_primary()`'s melt emits.
  finalised <- long |>
    dplyr::mutate(unit = factor(unit, levels = c("ha", "tonnes"))) |>
    dplyr::select(-fao_flag)
  result <- whep:::.attach_production_flags(finalised, lookup) |>
    tibble::as_tibble()

  expect_equal(result$fao_flag, c("A", "E"))
  expect_setequal(
    names(lookup),
    c(whep:::.production_flag_key(), "fao_flag_folded")
  )
})

test_that("the parked lookup folds a key split across land_use labels", {
  # `.finalise_primary()` drops `land_use`, so the fold has to happen before
  # the re-join or one key would match two lookup rows.
  long <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_prod, ~item_prod_code, ~item_cbs,             ~item_cbs_code, ~live_anim,    ~live_anim_code, ~unit,    ~land_use,  ~value, ~fao_flag,
    2019L, "Spain", 203L,       "Wheat",    "15",            "Wheat and products",  2511L,          NA_character_, NA_character_,   "tonnes", "Cropland", 3e6,    "A",
    2019L, "Spain", 203L,       "Wheat",    "15",            "Wheat and products",  2511L,          NA_character_, NA_character_,   "tonnes", "Agriland", 2e6,    "A",
    2019L, "Spain", 203L,       "Barley",   "44",            "Barley and products", 2513L,          NA_character_, NA_character_,   "tonnes", "Cropland", 3e6,    "A",
    2019L, "Spain", 203L,       "Barley",   "44",            "Barley and products", 2513L,          NA_character_, NA_character_,   "tonnes", "Agriland", 2e6,    "E"
  )

  lookup <- whep:::.production_flag_lookup(long)

  expect_equal(nrow(lookup), 1L)
  expect_equal(lookup$item_prod_code, "15")
  expect_equal(lookup$fao_flag_folded, "A")
})

test_that("build_primary_production emits fao_flag from .raw_data", {
  # The end-to-end claim of whep#1044 over the part of the pipeline that runs
  # offline. `any_of()` here could never fail, so it kept reading as correct
  # while selecting nothing; `all_of()` plus `.ensure_fao_flag()` means the
  # column is either real or the build stops.
  raw <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_prod, ~item_prod_code, ~item_cbs,            ~item_cbs_code, ~live_anim,    ~live_anim_code, ~unit,    ~value, ~source,        ~fao_flag,
    2019L, "Spain", 203L,       "Wheat",    "15",            "Wheat and products", 2511L,          NA_character_, NA_character_,   "tonnes", 5e6,    "FAOSTAT_prod", "A",
    2019L, "Spain", 203L,       "Wheat",    "15",            "Wheat and products", 2511L,          NA_character_, NA_character_,   "ha",     1e6,    "FAOSTAT_prod", "E"
  )

  result <- suppressMessages(whep::build_primary_production(.raw_data = raw))

  expect_true("fao_flag" %in% names(result))
  expect_setequal(result$fao_flag, c("A", "E"))

  # And the column is emitted, all-NA, when the caller's raw data has none.
  unflagged <- suppressMessages(
    whep::build_primary_production(.raw_data = dplyr::select(raw, -fao_flag))
  )
  expect_true("fao_flag" %in% names(unflagged))
  expect_true(all(is.na(unflagged$fao_flag)))
})

# Reported meat tonnages for three items that reach the balance's Meat, Other
# (2735), next to a cattle meat whose herd FAOSTAT reports (whep#1487). The
# wheat rows are there because the yield step needs one crop area to pivot.
.make_meat_other_raw <- function() {
  fao_combined <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_prod,     ~item_prod_code, ~unit, ~value, ~source,        ~fao_flag,
    2010L, "Ghana", 81L,        "Wheat",        "15",            "ha",  1e3,    "FAOSTAT_prod", "A",
    2010L, "Ghana", 81L,        "Wheat",        "15",            "t",   2e3,    "FAOSTAT_prod", "A",
    2010L, "Ghana", 81L,        "Cattle meat",  "867",           "t",   2e4,    "FAOSTAT_prod", "A",
    2010L, "Ghana", 81L,        "Game meat",    "1163",          "t",   3e5,    "FAOSTAT_prod", "A",
    2010L, "Ghana", 81L,        "Other meat",   "1166",          "t",   4e4,    "FAOSTAT_prod", "E",
    2010L, "Ghana", 81L,        "Snails",       "1176",          "t",   5e3,    "FAOSTAT_prod", "I"
  )
  fao_liv_all <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_prod, ~item_prod_code, ~unit,   ~value, ~source,
    2010L, "Ghana", 81L,        "Cattle",   "961",           "LU",    1e6,    "FAOSTAT_prod",
    2010L, "Ghana", 81L,        "Cattle",   "961",           "heads", 1.5e6,  "FAOSTAT_prod"
  )
  list(fao_combined = fao_combined, fao_liv_all = fao_liv_all)
}

# Steps 6-8 of `.read_production()`: combine, yields, assembly. The chain keys
# on `area_code` and the label goes back on before assembly (whep#981).
.run_meat_chain <- function(raw) {
  labels <- whep:::.area_label_lookup(raw$fao_combined)
  primary_raw <- whep:::.combine_primary_raw(raw$fao_combined, raw$fao_liv_all)
  cbs_prod_raw <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~item_cbs,     ~t_cbs,
    2010L, 81L,        2511,           "Wheat",       2e3,
    2010L, 81L,        2731,           "Bovine Meat", 2e4,
    2010L, 81L,        2735,           "Meat, Other", 3.45e5
  )
  whep:::.compute_yields(primary_raw, cbs_prod_raw) |>
    whep:::.attach_area_label(labels) |>
    whep:::.assemble_production_raw(
      whep:::.attach_area_label(primary_raw, labels)
    )
}

test_that("game meat keeps its tonnes through a synthetic Game herd (#1487)", {
  # The Game herd is derived from the tonnage, and the yield step needs the
  # herd to carry the tonnage at all. Building it after assembly found no
  # tonnes left and emitted neither tonnes nor stocks.
  result <- suppressMessages(.run_meat_chain(.make_meat_other_raw()))
  game_t <- result |> dplyr::filter(item_prod_code == "1163", unit == "tonnes")
  game_stock <- result |> dplyr::filter(item_prod_code == "1190")

  expect_equal(game_t$value, 3e5)
  expect_equal(game_t$fao_flag, "A")
  expect_equal(
    game_stock |> dplyr::filter(unit == "LU") |> dplyr::pull(value),
    3 * 3e5
  )
  expect_equal(
    game_stock |> dplyr::filter(unit == "heads") |> dplyr::pull(value),
    0.3 * 3e5
  )
})

test_that("meat of an animal with no herd passes its tonnes through (#1487)", {
  # Other meat (1166) and snails (1176) map to Animals live nes (1171), which
  # has no stock anywhere. With no herd there is no yield to carry them, so
  # the reported tonnage is emitted as reported rather than dropped.
  raw <- .make_meat_other_raw()
  result <- suppressMessages(.run_meat_chain(raw))
  reported <- raw$fao_combined |>
    dplyr::filter(unit == "t", item_prod_code != "15") |>
    dplyr::select(item_prod_code, reported = value)
  emitted <- result |>
    dplyr::filter(unit == "tonnes", item_prod_code != "15") |>
    dplyr::select(item_prod_code, value, fao_flag, live_anim_code)

  # Every reported meat tonnage survives, each once.
  expect_equal(
    dplyr::left_join(reported, emitted, by = "item_prod_code")$value,
    reported$reported
  )
  expect_equal(
    emitted |> dplyr::filter(item_prod_code == "1166") |> dplyr::pull(fao_flag),
    "E"
  )
  expect_equal(
    emitted |>
      dplyr::filter(item_prod_code %in% c("1166", "1176")) |>
      dplyr::pull(live_anim_code),
    c("1171", "1171")
  )
  # No yield and no stock is invented for the herdless animal.
  expect_equal(nrow(result |> dplyr::filter(item_prod_code == "1171")), 0L)
  expect_false(
    any(result$unit %in% c("t_LU", "t_head") & result$item_prod_code == "1166")
  )
})

test_that("a herdless tonnage is not emitted twice beside a yield row", {
  # The pass-through is for tonnes the yield branch produced nothing for. A
  # product the branch does carry must not also come through it.
  yield_all <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~live_anim,
    ~live_anim_code, ~unit, ~source, ~t, ~fu2, ~t2, ~yield,
    2010L, "Spain", 203L, "Honey", "1182", "Bees", "1181", "t_head",
    "FAOSTAT_prod", 30, 10, 30, 3,
    2010L, "Spain", 203L, "Honey", "1182", "Bees", "1181", NA,
    "FAOSTAT_prod", 30, NA, 30, NA
  )

  result <- suppressMessages(whep:::.assemble_production_raw(yield_all))

  expect_equal(
    result |> dplyr::filter(unit == "tonnes") |> dplyr::pull(value),
    30
  )
})

test_that("the synthetic game-meat stock claims no FAOSTAT flag", {
  # LU = tonnes * 3 for an item FAOSTAT reports no stock for at all, so the
  # meat tonnage's flag does not describe these rows.
  df <- tibble::tribble(
    ~year, ~area,   ~area_code, ~item_prod,  ~item_prod_code, ~unit, ~value, ~source,        ~fao_flag,
    2019L, "Spain", 203L,       "Game meat", "1163",          "t",   100,    "FAOSTAT_prod", "A"
  )

  result <- whep:::.add_game_meat(df)

  expect_equal(
    result |> dplyr::filter(unit == "t") |> dplyr::pull(fao_flag),
    "A"
  )
  expect_true(
    all(is.na(result |> dplyr::filter(unit != "t") |> dplyr::pull(fao_flag)))
  )
  expect_equal(
    result |> dplyr::filter(unit != "t") |> dplyr::pull(item_prod_code),
    c("1190", "1190")
  )
})

test_that(".read_fao_crop_liv reports a pin with no Flag column", {
  # Not merely tolerated. Every row of `faostat-production` carries a flag, so
  # an absent column means the pin was rebuilt without one -- and everything
  # downstream would complete `fao_flag` with NA and still satisfy every shape
  # check, which is the shape that hid whep#1044.
  raw <- tibble::tribble(
    ~`Item Code`, ~Item,   ~`Area Code`, ~Unit, ~Element,    ~Year, ~Value, ~Flag,
    15,           "Wheat", 203,          "t",   "Production", 2019L, 5e6,   "A"
  )
  local_mocked_bindings(
    .read_input = function(name, years = NULL, year_col = NULL, ...) {
      data.table::as.data.table(raw)
    }
  )
  expect_no_warning(
    suppressMessages(whep:::.read_fao_crop_liv(years = 2019L)),
    class = "whep_warn_missing_prod_flag"
  )

  local_mocked_bindings(
    .read_input = function(name, years = NULL, year_col = NULL, ...) {
      data.table::as.data.table(dplyr::select(raw, -Flag))
    }
  )
  expect_warning(
    suppressMessages(whep:::.read_fao_crop_liv(years = 2019L)),
    class = "whep_warn_missing_prod_flag"
  )
})

# -- Live-animal stocks with no product tonnage (whep#1050) --------------------

test_that(".assemble_production_raw keeps a stock with no product tonnage", {
  # Issue whep#1050: head and LU counts were derived from the
  # yield_all frame, which only carries a live animal where
  # `items_prod_full` gives it a product AND that product's tonnage
  # survived `.impute_missing_values()`.
  # A country that keeps donkeys but reports no donkey meat therefore lost its
  # whole reported herd. Measured on the 2020 world build, asses fell from
  # 52.17 M head in 124 areas to 7.81 M in 9, and mules from 7.88 M to 0.67 M.
  yield_all <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~live_anim,
    ~live_anim_code, ~unit, ~source, ~fu2, ~t2, ~yield,
    2020L, "Spain", 203L, "Eggs", "1062", "Chickens, layers", "1052",
    "t_head", "FAOSTAT_prod", 3, 9, 3
  ) |>
    # The tonnage was reported, so the imputed `t2` is the reported `t`.
    dplyr::mutate(t = t2)
  # The same layers stock, plus an asses stock no product row can carry.
  stocks <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~unit, ~value,
    ~source,
    2020L, "Spain", 203L, "Chickens, layers", "1052", "heads", 3,
    "FAOSTAT_prod",
    2020L, "Spain", 203L, "Asses", "1107", "heads", 50, "FAOSTAT_prod",
    2020L, "Spain", 203L, "Asses", "1107", "LU", 40, "FAOSTAT_prod"
  )

  result <- suppressMessages(
    whep:::.assemble_production_raw(yield_all, stocks)
  )
  asses <- result |> dplyr::filter(item_prod_code == "1107")

  expect_equal(sort(asses$value), c(40, 50))
  expect_setequal(asses$unit, c("LU", "heads"))
  expect_equal(unique(asses$item_cbs), "Asses")
  # The layers stock was already carried by the yield branch, so restoring it
  # must not add a second row: the head count would otherwise double.
  layers <- result |>
    dplyr::filter(item_prod_code == "1052", unit == "heads")
  expect_equal(nrow(layers), 1L)
  expect_equal(layers$value, 3)
})

test_that(".assemble_production_raw restores no aggregate live-animal code", {
  # `.combine_livestock()` completes the year axis against every item in the
  # emissions pin, which carries FAO's own aggregates ("Sheep and Goats",
  # "Mules and Asses", "All Animals"). Those are sums of rows already present,
  # so restoring one would double count the herd. Only the curated live
  # animals of `animals_codes` are eligible.
  yield_all <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~live_anim,
    ~live_anim_code, ~unit, ~source, ~fu2, ~t2, ~yield,
    2020L, "Spain", 203L, "Eggs", "1062", "Chickens, layers", "1052",
    "t_head", "FAOSTAT_prod", 3, 9, 3
  ) |>
    # The tonnage was reported, so the imputed `t2` is the reported `t`.
    dplyr::mutate(t = t2)
  stocks <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~unit, ~value,
    ~source,
    2020L, "Spain", 203L, "Sheep and Goats", "1749", "heads", 1e6,
    "FAOSTAT_prod",
    2020L, "Spain", 203L, "All Animals", "1755", "heads", 9e6, "FAOSTAT_prod"
  )

  result <- suppressMessages(
    whep:::.assemble_production_raw(yield_all, stocks)
  )

  expect_false(any(result$item_prod_code %in% c("1749", "1755")))
})

test_that(".assemble_production_raw reports a stock it cannot name", {
  # A live animal with no `items_full` row cannot be emitted as a production
  # row at all, because it has no `item_cbs` identity. Dropping it silently is
  # what hid the defect in the first place, so say so. No curated live animal
  # is in this class since whep#1107, so the case has to be built by hand: an
  # `animals_codes` code that `items_full` does not carry.
  yield_all <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~live_anim,
    ~live_anim_code, ~unit, ~source, ~fu2, ~t2, ~yield,
    2020L, "Spain", 203L, "Eggs", "1062", "Chickens, layers", "1052",
    "t_head", "FAOSTAT_prod", 3, 9, 3
  ) |>
    # The tonnage was reported, so the imputed `t2` is the reported `t`.
    dplyr::mutate(t = t2)
  stocks <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~unit, ~value,
    ~source,
    2020L, "Spain", 203L, "Hogs", "1051", "heads", 1e6, "FAOSTAT_prod"
  )
  items <- whep::items_full |>
    dplyr::filter(as.integer(.data$item_cbs_code) != 1051L)

  expect_warning(
    result <- suppressMessages(
      whep:::.assemble_production_raw(yield_all, stocks, items = items)
    ),
    class = "whep_warn_unnamed_live_anim"
  )
  expect_false(any(result$item_prod_code == "1051"))
})

test_that("breeding swine reach production now that 1051 is named", {
  # whep#1107: FAOSTAT publishes swine as two disjoint stock items, 1049
  # "Swine, market" and 1051 "Swine, breeding". 1051 had no `items_full` row,
  # so `.name_live_anim()` could give it no identity and the whole breeding
  # herd was dropped. This is the regression guard on the row.
  yield_all <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~live_anim,
    ~live_anim_code, ~unit, ~source, ~fu2, ~t2, ~yield,
    2020L, "Spain", 203L, "Eggs", "1062", "Chickens, layers", "1052",
    "t_head", "FAOSTAT_prod", 3, 9, 3
  ) |>
    # The tonnage was reported, so the imputed `t2` is the reported `t`.
    dplyr::mutate(t = t2)
  stocks <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~unit, ~value,
    ~source,
    2020L, "Spain", 203L, "Hogs", "1051", "heads", 1e6, "FAOSTAT_prod"
  )

  expect_no_warning(
    result <- suppressMessages(
      whep:::.assemble_production_raw(yield_all, stocks)
    ),
    class = "whep_warn_unnamed_live_anim"
  )
  restored <- result |> dplyr::filter(.data$item_prod_code == "1051")
  expect_equal(nrow(restored), 1L)
  expect_equal(restored$value, 1e6)
  expect_equal(restored$item_prod, "Hogs")
  expect_equal(restored$unit, "heads")
})

test_that("slaughter item names cover breeding swine 1051 (whep#1149)", {
  nm <- whep:::.slaughter_item_names()
  expect_false(anyNA(nm$item_cbs_name))
  expect_false(anyDuplicated(nm$item_cbs_code) > 0)
  expect_equal(nm$item_cbs_name[nm$item_cbs_code == 1051], "Hogs")
  expect_equal(nm$item_cbs_name[nm$item_cbs_code == 1049], "Pigs")
  expect_false(1051 %in% whep::items_cbs$item_cbs_code)
})

test_that("slaughter map covers every poultry species (#1381)", {
  smap <- whep:::.build_slaughter_map()
  pairs <- tibble::tribble(
    ~meat_prod_code, ~item_cbs_code,
    1069,            1068,
    1073,            1072,
    1080,            1079
  )
  matched <- dplyr::inner_join(
    pairs,
    smap,
    by = c("meat_prod_code", "item_cbs_code")
  )
  expect_equal(nrow(matched), nrow(pairs))
  expect_equal(anyDuplicated(smap), 0L)
})

# -- FAOSTAT item vocabulary (whep#1302) ---------------------------------------

# Every item code that carries "Area harvested" in the pinned
# `faostat-production` (version 20260325T111448Z-4fffe), with FAOSTAT's own
# item name. A code that is in neither `items_prod_full` nor the deliberate
# exclusions below matches no WHEP item, so all of its rows are dropped without
# a message: that is how flax fibre (771) went missing (whep#1302).
.faostat_qcl_area_items <- function() {
  testthat::test_path("fixtures", "faostat_qcl_area_items.csv") |>
    readr::read_csv(show_col_types = FALSE, col_types = "ic")
}

# FAOSTAT aggregates of items that are mapped one by one. Mapping one would
# count its members twice.
.faostat_qcl_excluded_items <- function() {
  tibble::tribble(
    ~item_code, ~reason,
    17530L,     "Fibre Crops, Fibre Equivalent: aggregate of fibre items"
  )
}

test_that("every FAOSTAT item with harvested area is mapped or excluded", {
  area_items <- .faostat_qcl_area_items()
  known <- c(
    whep::items_prod_full$item_prod_code,
    as.character(.faostat_qcl_excluded_items()$item_code)
  )

  unmapped <- area_items |>
    dplyr::filter(!as.character(.data$item_code) %in% known)

  expect_equal(nrow(unmapped), 0L, info = paste(unmapped$item, collapse = "; "))
  # An exclusion that no longer carries area is stale, not harmless.
  expect_true(all(
    .faostat_qcl_excluded_items()$item_code %in% area_items$item_code
  ))
})

test_that("flax fibre 771 maps to the CBS item 773 mapped to", {
  items <- whep::items_prod_full
  flax <- items |> dplyr::filter(.data$item_prod_code %in% c("771", "773"))

  expect_equal(nrow(flax), 2L)
  expect_equal(
    flax$item_prod[flax$item_prod_code == "771"],
    "Flax, raw or retted"
  )
  expect_equal(dplyr::n_distinct(flax$item_cbs_code), 1L)
  expect_equal(unique(flax$item_cbs_code), 2664)
  expect_equal(dplyr::n_distinct(flax$Name_biomass), 1L)
})

test_that("flax fibre 771 area is consolidated onto Linum with linseed", {
  # whep#1302: FAOSTAT books flax fibre on 771 "Flax, raw or retted", while
  # primary_double.csv named 773, which the current pin does not report. Linum
  # (772) then carried linseed's area alone.
  yield_raw <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~unit,
    ~yield_c, ~fu, ~t, ~source,
    2010L, "France", 68L, "Linseed", "333", "t_ha",
    0.8, 100, 80, "FAOSTAT_prod",
    2010L, "France", 68L, "Flax, raw or retted", "771", "t_ha",
    2.5, 20, 50, "FAOSTAT_prod"
  )

  out <- whep:::.handle_double_products(yield_raw, whep::primary_double)

  linum <- out |> dplyr::filter(.data$item_prod_code == "772")
  expect_equal(nrow(linum), 1L)
  expect_equal(linum$fu, 120)
  expect_equal(linum$t, 130)
  flax <- out |> dplyr::filter(.data$item_prod_code == "771")
  expect_equal(nrow(flax), 1L)
  expect_equal(flax$t, 50)
  # The product keeps its tonnes; its area is Linum's.
  expect_true(is.na(flax$fu))
})

test_that("flax fibre 771 reaches assembled production with a CBS item", {
  yield_all <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~live_anim,
    ~live_anim_code, ~unit, ~source, ~fu2, ~t2, ~yield,
    2010L, "France", 68L, "Flax, raw or retted", "771", NA_character_,
    NA_character_,
    "t_ha", "FAOSTAT_prod", NA, 50, NA
  ) |>
    # The tonnage was reported, so the imputed `t2` is the reported `t`.
    dplyr::mutate(t = t2)

  result <- suppressMessages(whep:::.assemble_production_raw(yield_all))

  flax <- result |> dplyr::filter(.data$unit == "tonnes")
  expect_equal(nrow(flax), 1L)
  expect_equal(flax$value, 50)
  expect_equal(flax$item_cbs_code, 2664)
})

# -- Flax fibre on a straw basis (whep#1351) -----------------------------------

.flax_raw_fixture <- function() {
  tibble::tribble(
    ~`Item Code`, ~Item,               ~`Area Code`, ~Unit, ~Element,         ~Year, ~Value,   ~Flag,
    771,          "Flax, raw or retted", 68,         "t",   "Production",     1990L, 77000,    "E",
    771,          "Flax, raw or retted", 68,         "t",   "Production",     2010L, 372099.5, "A",
    771,          "Flax, raw or retted", 68,         "t",   "Production",     2012L, 470543.6, "A",
    771,          "Flax, raw or retted", 68,         "t",   "Production",     2020L, 744300,   "A",
    771,          "Flax, raw or retted", 68,         "ha",  "Area harvested", 2020L, 120000,   "A",
    771,          "Flax, raw or retted", 183,        "t",   "Production",     1995L, 7246,     "A",
    771,          "Flax, raw or retted", 183,        "t",   "Production",     2020L, 40,       "A",
    771,          "Flax, raw or retted", 57,         "t",   "Production",     2010L, 42000,    "A",
    15,           "Wheat",               68,         "t",   "Production",     2010L, 3.8e7,    "A"
  )
}

.flax_fibre_fixture <- function() {
  tibble::tribble(
    ~area_code, ~year, ~fibre_t,
    68,         1990L, 77000,
    68,         2010L, 66970,
    68,         2012L, 84700,
    183,        1995L, 1728,
    57,         2010L, 41000
  )
}

.flax_basis <- function(
  raw = .flax_raw_fixture(),
  fibre = .flax_fibre_fixture()
) {
  dt <- data.table::as.data.table(raw)
  data.table::setnames(
    dt,
    c(
      "Item Code",
      "Item",
      "Area Code",
      "Unit",
      "Element",
      "Year",
      "Value",
      "Flag"
    ),
    c(
      "item_prod_code",
      "item_prod",
      "area_code",
      "unit",
      "element",
      "year",
      "value",
      "fao_flag"
    )
  )
  testthat::local_mocked_bindings(
    .read_flax_fibre_old = function() data.table::as.data.table(fibre),
    .env = parent.frame()
  )
  suppressMessages(whep:::.flax_to_fibre_basis(dt)) |>
    tibble::as_tibble()
}

.flax_value <- function(out, area, yr, unit_ = "t") {
  out |>
    dplyr::filter(
      area_code == area,
      year == yr,
      unit == unit_,
      item_prod_code == 771
    ) |>
    dplyr::pull(value)
}

test_that(".flax_to_fibre_basis takes FAO's 773 fibre tonnes where it has one", {
  out <- .flax_basis()
  # France 2010: FAOSTAT 771 reports 372,100 t of straw; the old 773 series
  # reports 66,970 t of fibre for the same country-year.
  expect_equal(.flax_value(out, 68, 2010L), 66970)
  expect_equal(.flax_value(out, 68, 2012L), 84700)
  expect_equal(.flax_value(out, 183, 1995L), 1728)
  # The converted value is not the figure FAOSTAT published under 771.
  expect_true(is.na(
    out |>
      dplyr::filter(
        item_prod_code == 771,
        area_code == 68,
        year == 2010L,
        unit == "t"
      ) |>
      dplyr::pull(fao_flag)
  ))
})

test_that(".flax_to_fibre_basis scales post-overlap straw by the overlap ratio", {
  out <- .flax_basis()
  ratio <- stats::median(c(66970 / 372099.5, 84700 / 470543.6))
  expect_equal(.flax_value(out, 68, 2020L), 744300 * ratio)
  expect_lt(.flax_value(out, 68, 2020L), 744300 * 0.25)
})

test_that(".flax_to_fibre_basis leaves rows outside the straw spans alone", {
  out <- .flax_basis()
  # France before 1991, Romania after 2011, every other country, every other
  # item and the harvested area are already on their own basis.
  expect_equal(.flax_value(out, 68, 1990L), 77000)
  expect_equal(.flax_value(out, 183, 2020L), 40)
  expect_equal(.flax_value(out, 57, 2010L), 42000)
  expect_equal(.flax_value(out, 68, 2020L, "ha"), 120000)
  expect_equal(
    out |> dplyr::filter(item_prod_code == 15) |> dplyr::pull(value),
    3.8e7
  )
  expect_equal(nrow(out), nrow(.flax_raw_fixture()))
})

test_that(".flax_to_fibre_basis does not read the old pin without flax", {
  raw <- dplyr::filter(.flax_raw_fixture(), `Item Code` != 771)
  testthat::local_mocked_bindings(
    .read_flax_fibre_old = function() stop("old pin read")
  )
  dt <- data.table::as.data.table(raw)
  data.table::setnames(
    dt,
    c("Item Code", "Area Code", "Unit", "Element", "Year", "Value"),
    c("item_prod_code", "area_code", "unit", "element", "year", "value")
  )
  expect_equal(nrow(whep:::.flax_to_fibre_basis(dt)), 1L)
})

test_that(".flax_to_fibre_basis refuses straw it has no fibre ratio for", {
  # With no 773 overlap for France, the 2020 straw tonnes have nothing to be
  # converted with. Passing them through would put stems back into fibre.
  fibre <- dplyr::filter(.flax_fibre_fixture(), area_code != 68)
  expect_supplied_guard(
    # The old pin is supplied and non-zero; only France's overlap is absent.
    identity = all(fibre$fibre_t > 0),
    guard = .flax_basis(fibre = fibre)
  )
})

# -- `area` is a year-varying label, never a year-axis key (whep#981) ---------
#
# A bucket's `area` label comes from the polity its code resolves to in each
# year, so a bucket whose polity changes carries a different label on each side
# of the change: 42 buckets did on the 1850-2023 FAOSTAT read, e.g. 238
# "Ethiopia (1952-1993)" -> "Ethiopia" at 1993. With the label in a fill or a
# completion key, each label was its own series: neither side could
# interpolate across the change, and each was carried flat over the other's
# years as a second row for the same code.

.relabelled_years <- function(years, change) {
  dplyr::if_else(years < change, "Ethiopia (1952-1993)", "Ethiopia")
}

test_that(".compute_yields interpolates a yield across a label change", {
  years <- 1990:1996
  # Tonnes every year; hectares reported up to 1991 (2 t/ha) and from 1994
  # (4 t/ha), so the 1992-1993 yields are interpolated across 1993's change.
  primary_raw <- dplyr::bind_rows(
    tibble::tibble(
      year = years,
      unit = "t",
      value = c(200, 200, 300, 300, 400, 400, 400)
    ),
    tibble::tibble(
      year = c(1990L, 1991L, 1994L, 1995L, 1996L),
      unit = "ha",
      value = 100
    )
  ) |>
    dplyr::mutate(
      area = .relabelled_years(year, 1993L),
      area_code = 238L,
      item_prod = "Wheat",
      item_prod_code = "15",
      source = "FAOSTAT_prod",
      fao_flag = "A"
    )
  cbs_prod_raw <- tibble::tibble(
    year = integer(),
    area_code = integer(),
    item_cbs_code = double(),
    item_cbs = character(),
    t_cbs = double()
  )

  result <- whep:::.compute_yields(primary_raw, cbs_prod_raw) |>
    tibble::as_tibble() |>
    dplyr::filter(item_prod_code == "15", unit == "t_ha") |>
    dplyr::arrange(year)

  expect_equal(result$year, years)
  expect_equal(result$yield, c(2, 2, 2 + 2 / 3, 2 + 4 / 3, 4, 4, 4))
})

test_that(".combine_livestock fills one herd series across a label change", {
  # `n > 40` years is what makes a gap interpolated rather than zero-filled.
  years <- 1960:2005
  reported <- setdiff(years, 1992:1993)
  fao_combined <- tibble::tibble(
    year = reported,
    area = .relabelled_years(reported, 1993L),
    area_code = 238L,
    item_prod_code = "1096",
    element = "Stocks",
    unit = "An",
    value = dplyr::if_else(reported < 1993L, 100, 400)
  )
  fao_stocks <- tibble::tibble(
    year = years,
    area = .relabelled_years(years, 1993L),
    area_code = 238L,
    item_cbs_code = 1096,
    item_cbs = "Horses",
    value = 1
  )

  horses <- whep:::.combine_livestock(
    fao_combined,
    fao_stocks,
    whep::animals_codes
  ) |>
    dplyr::filter(!is.na(item_cbs)) |>
    dplyr::arrange(year)

  expect_equal(horses$year, years)
  expect_equal(horses$value[horses$year %in% 1992:1993], c(200, 300))
})

test_that(".fill_pre_faostat back-casts one series across a label change", {
  # A historical anchor labelled with the code's current name and FAOSTAT's
  # 1961 anchor labelled with its 1961 polity are one series, so the years
  # between them interpolate instead of each being carried flat on its own.
  key <- tibble::tibble(
    area_code = 238L,
    item_prod = "Horse meat",
    item_prod_code = "1097",
    item_cbs = "Horse meat",
    item_cbs_code = 2735,
    land_use = "Agriland",
    live_anim = "Horses",
    live_anim_code = "1096",
    unit = "t_head"
  )
  anchors <- tibble::tribble(
    ~year, ~area, ~value, ~source,
    1950L, "Ethiopia", 0.1, "historical_test",
    1961L, "Ethiopia (1952-1993)", 0.2, "FAOSTAT_prod"
  ) |>
    dplyr::cross_join(key)
  df <- dplyr::bind_rows(anchors, tibble::tibble(year = 1951:1960))
  land_wide <- tibble::tibble(
    year = 1950:1961,
    area_code = 238L,
    Cropland = 1,
    Pasture = 1,
    agriland = 2
  )

  result <- whep:::.fill_pre_faostat(
    df,
    land_wide,
    join_keys = c("year", "area_code")
  ) |>
    dplyr::filter(item_prod_code == "1097") |>
    dplyr::arrange(year)

  expect_equal(result$year, 1950:1961)
  expect_equal(result$value, seq(0.1, 0.2, length.out = 12))
  expect_false(anyNA(result$area))
})

test_that("a bucket-year with two labels stops the code-keyed chain", {
  # Keying on the code alone is sound only while each (year, area_code) has
  # one label (whep#563). Two labels mean two territories share the code, and
  # the code-keyed chain would sum them.
  labelled <- tibble::tribble(
    ~year, ~area_code, ~area,
    2015L, 206L, "Sudan",
    2015L, 206L, "South Sudan",
    2015L, 203L, "Spain"
  )

  expect_error(
    whep:::.area_label_lookup(labelled),
    class = "whep_error_bucket_two_labels"
  )
})

test_that("the label goes back on each row from its own bucket-year", {
  labels <- whep:::.area_label_lookup(
    tibble::tribble(
      ~year, ~area_code, ~area,
      1990L, 238L, "Ethiopia (1952-1993)",
      1995L, 238L, "Ethiopia",
      1990L, 203L, "Spain"
    )
  )
  rows <- tibble::tibble(
    year = c(1990L, 1992L, 1994L, 1995L, 2020L, 1990L, 1990L),
    area_code = c(238L, 238L, 238L, 238L, 238L, 203L, 999L),
    area = "stale"
  )

  result <- whep:::.attach_area_label(rows, labels)

  # A year with no label of its own takes the nearest one of the same code,
  # and a code with no label anywhere gets none.
  expect_equal(
    result$area,
    c(
      "Ethiopia (1952-1993)",
      "Ethiopia (1952-1993)",
      "Ethiopia",
      "Ethiopia",
      "Ethiopia",
      "Spain",
      NA
    )
  )
  expect_s3_class(result, "tbl_df")
})

test_that("historical rows reject a conflicting reporting identity", {
  historical <- tibble::tribble(
    ~year, ~area_code, ~reporting_polity_code, ~item_prod_code, ~unit, ~value,
    1950L, 165L, "PAK-1949-1971", "156", "tonnes", 7849000
  )
  expect_error(
    whep:::.prepare_historical_production(historical, 1950L),
    class = "whep_error_historical_identity"
  )
  historical$reporting_polity_code <- "unknown-source-identity"
  expect_error(
    whep:::.prepare_historical_production(historical, 1950L),
    class = "whep_error_historical_identity"
  )
  historical$reporting_polity_code <- "PAK-WP-1949-1971"
  out <- whep:::.prepare_historical_production(historical, 1950L)
  expect_equal(out$value, historical$value)
  expect_equal(out$area_code, historical$area_code)
})
test_that("every supplied historical identity is checked", {
  x <- tibble::tribble(
    ~year, ~area_code, ~reporting_polity_code, ~polity_code, ~item_prod_code, ~unit, ~value,
    1950L, 165L, "PAK-WP-1949-1971", "PAK-1949-1971", "156", "tonnes", 7849000
  )
  expect_error(
    whep:::.prepare_historical_production(x, 1950L),
    class = "whep_error_historical_identity"
  )
  x$reporting_polity_code <- ""
  expect_error(
    whep:::.prepare_historical_production(x, 1950L),
    class = "whep_error_historical_identity"
  )
  x$polity_code <- "PAK-WP-1949-1971"
  expect_equal(whep:::.prepare_historical_production(x, 1950L)$value, x$value)
  x$reporting_polity_code <- NA_character_
  expect_equal(whep:::.prepare_historical_production(x, 1950L)$value, x$value)
  x$reporting_polity_code <- "  "
  expect_equal(whep:::.prepare_historical_production(x, 1950L)$value, x$value)
})

test_that("legacy identities and unresolved areas have explicit behavior", {
  x <- tibble::tribble(
    ~year, ~area_code, ~polity_code, ~item_prod_code, ~unit, ~value,
    1950L, 165L, "PAK-WP-1949-1971", "156", "tonnes", 7849000
  )
  expect_equal(whep:::.prepare_historical_production(x, 1950L)$value, x$value)
  x$polity_code <- "PAK-1949-1971"
  expect_error(
    whep:::.prepare_historical_production(x, 1950L),
    class = "whep_error_historical_identity"
  )
  x$area_code <- 999999L
  expect_error(
    whep:::.prepare_historical_production(x, 1950L),
    class = "whep_error_historical_identity"
  )
  x$area_code <- 165L
  x$polity_code <- NA_character_
  expect_equal(whep:::.prepare_historical_production(x, 1950L)$value, x$value)
})

# -- Pre-split SSD -> 206 grassland conservation under un-fold (#680) ----------

test_that(".read_land_areas maps pre-split SSD to 206 under un-fold, conserving grassland", {
  skip_if_not_installed("withr")
  withr::local_options(whep.unfold_predecessor_bucket = "all")
  local_mocked_bindings(
    .read_input = function(name, years = NULL, year_col = NULL, ...) {
      data.table::as.data.table(
        tibble::tribble(
          ~ISO3, ~Year, ~Land_Use, ~Area_Mha, ~C_stock_Tg,
          "SDN", 2010L, "pastr",   20,        200,
          "SSD", 2010L, "pastr",   5,         50,
          "SDN", 2011L, "pastr",   20,        200,
          "SSD", 2011L, "pastr",   5,         50,
          "SDN", 2012L, "pastr",   20,        200,
          "SSD", 2012L, "pastr",   5,         50
        )
      )
    }
  )

  land <- suppressWarnings(whep:::.read_land_areas())
  expect_true(all(land$area_code[land$year <= 2011L] == 206L))
  expect_equal(land$area_code[land$year == 2012L & land$iso3c == "SDN"], 276L)
  expect_equal(land$area_code[land$year == 2012L & land$iso3c == "SSD"], 277L)

  grass <- whep:::.build_grassland(land)
  by_yr <- grass |>
    dplyr::summarise(total_ha = sum(.data$value), .by = "year") |>
    dplyr::arrange(.data$year)
  expect_equal(by_yr$total_ha, rep(25e6, 3L))
  expect_equal(
    grass$value[grass$year == 2011L & grass$area_code == 206L],
    25e6
  )
})

# -- Predecessor fodder inheritance conservation (#680) ------------------------

.fodder_split_items <- function() {
  tibble::tribble(
    ~item_prod,        ~item_prod_code, ~Name_biomass,    ~Name_Eurostat,
    "Forage products", "651",           "Forage biomass", NA_character_
  )
}

.fodder_split_biomass <- function() {
  tibble::tribble(
    ~Name_biomass,    ~Product_kgDM_kgFM, ~Product_kgN_kgDM,
    "Forage biomass", 0.25,               0.025
  )
}

.fodder_split_euadb_empty <- function() {
  tibble::tibble(
    year = integer(),
    area = character(),
    area_code = integer(),
    Name_Eurostat = character(),
    Label = character(),
    Unit = character(),
    value = numeric()
  )
}

test_that(".combine_fodder conserves 100% of forage t and ha across 206 -> 276 + 277 split (Case 1: post-window row)", {
  skip_if_not_installed("withr")

  # Predecessor 206 has fodder rows in 2011 and 2012 (faostat-production-old
  # shape). Successors 276 and 277 have different crop areas and dry-matter
  # yields in 2012.
  i_fodder <- tibble::tribble(
    ~year, ~area,            ~area_code, ~item_prod,        ~item_prod_code, ~value,
    2011L, "Sudan (former)", 206L,       "Forage products", "651",           1000,
    2012L, "Sudan (former)", 206L,       "Forage products", "651",           1200
  )

  # Folded dm_yield: 206 combines 276 (ha=800, y=4.0 -> dm=800) and 277
  # (ha=200, y=2.0 -> dm=100), so combined yield_dm = (800+100)*4/1000 = 3.6.
  dm_folded <- tibble::tribble(
    ~year, ~area_code, ~ha,   ~yield_dm,
    2011L, 206L,       1000,  3.5,
    2012L, 206L,       1000,  3.6
  )
  dm_unfolded <- tibble::tribble(
    ~year, ~area_code, ~ha,   ~yield_dm,
    2011L, 206L,       1000,  3.5,
    2012L, 276L,       800,   4.0,
    2012L, 277L,       200,   2.0
  )

  withr::with_options(list(whep.unfold_predecessor_bucket = "none"), {
    folded <- whep:::.combine_fodder(
      i_fodder,
      .fodder_split_euadb_empty(),
      dm_folded,
      .fodder_split_items(),
      .fodder_split_biomass()
    )
  })

  withr::with_options(list(whep.unfold_predecessor_bucket = "all"), {
    unfolded <- suppressWarnings(whep:::.combine_fodder(
      i_fodder,
      .fodder_split_euadb_empty(),
      dm_unfolded,
      .fodder_split_items(),
      .fodder_split_biomass()
    ))
  })

  f_2012 <- dplyr::filter(folded, .data$year == 2012L)
  u_2012 <- dplyr::filter(unfolded, .data$year == 2012L)

  expect_setequal(unique(u_2012$area_code), c(276L, 277L))
  expect_true(all(u_2012$source == "DM_yield_estimate_predecessor_split"))

  # 100% conservation of BOTH forage tonnes and forage hectares (0.0% loss).
  expect_equal(
    sum(u_2012$value[u_2012$unit == "t"]),
    sum(f_2012$value[f_2012$unit == "t"])
  )
  expect_equal(
    sum(u_2012$value[u_2012$unit == "ha"]),
    sum(f_2012$value[f_2012$unit == "ha"])
  )
  # Fodder ha shares match crop harvested area shares (80% / 20%).
  ha_276 <- u_2012$value[u_2012$area_code == 276L & u_2012$unit == "ha"]
  ha_277 <- u_2012$value[u_2012$area_code == 277L & u_2012$unit == "ha"]
  expect_equal(ha_276 / (ha_276 + ha_277), 0.8)
})

test_that(".combine_fodder conserves 100% of forage t and ha across split-year carryover (Case 2: 206 -> 276+277 and 62 -> 238+178)", {
  skip_if_not_installed("withr")

  # Predecessor 206 ends at 2011; 276/277 appear in dm_yield in 2012 with zero
  # fodder rows of their own.
  i_fodder_sdn <- tibble::tribble(
    ~year, ~area,            ~area_code, ~item_prod,        ~item_prod_code, ~value,
    2011L, "Sudan (former)", 206L,       "Forage products", "651",           1000
  )
  dm_folded_sdn <- tibble::tribble(
    ~year, ~area_code, ~ha,   ~yield_dm,
    2011L, 206L,       1000,  4.0,
    2012L, 206L,       1000,  3.6
  )
  dm_unfolded_sdn <- tibble::tribble(
    ~year, ~area_code, ~ha,   ~yield_dm,
    2011L, 206L,       1000,  4.0,
    2012L, 276L,       800,   4.0,
    2012L, 277L,       200,   2.0
  )

  # Folded baseline with 2012 in the year universe (via an unrelated EU row).
  eu_anchor <- tibble::tribble(
    ~year, ~area,   ~area_code, ~Name_Eurostat, ~Label,  ~Unit,  ~value,
    2012L, "Spain", 203L,       "Other",        "Area",  "Mha",  0.1,
    2012L, "Spain", 203L,       "Other",        "Yield", "kg/ha", 100
  )
  items_with_eu <- dplyr::bind_rows(
    .fodder_split_items(),
    tibble::tribble(
      ~item_prod, ~item_prod_code, ~Name_biomass,    ~Name_Eurostat,
      "Clover",   "640",           "Forage biomass", "Other"
    )
  )

  withr::with_options(list(whep.unfold_predecessor_bucket = "none"), {
    folded_sdn <- whep:::.combine_fodder(
      i_fodder_sdn,
      eu_anchor,
      dplyr::bind_rows(
        dm_folded_sdn,
        tibble::tibble(year = 2012L, area_code = 203L, ha = 500, yield_dm = 5)
      ),
      items_with_eu,
      .fodder_split_biomass()
    ) |>
      dplyr::filter(.data$area_code == 206L, .data$year == 2012L)
  })

  withr::with_options(list(whep.unfold_predecessor_bucket = "all"), {
    unfolded_sdn <- suppressWarnings(whep:::.combine_fodder(
      i_fodder_sdn,
      .fodder_split_euadb_empty(),
      dm_unfolded_sdn,
      .fodder_split_items(),
      .fodder_split_biomass()
    )) |>
      dplyr::filter(.data$year == 2012L)
  })

  expect_setequal(unique(unfolded_sdn$area_code), c(276L, 277L))
  expect_true(all(
    unfolded_sdn$source == "DM_yield_estimate_predecessor_split"
  ))
  expect_equal(
    sum(unfolded_sdn$value[unfolded_sdn$unit == "t"]),
    sum(folded_sdn$value[folded_sdn$unit == "t"])
  )
  expect_equal(
    sum(unfolded_sdn$value[unfolded_sdn$unit == "ha"]),
    sum(folded_sdn$value[folded_sdn$unit == "ha"])
  )

  # Ethiopia split: 62 -> 238 + 178 after 1992.
  i_fodder_eth <- tibble::tribble(
    ~year, ~area,          ~area_code, ~item_prod,        ~item_prod_code, ~value,
    1992L, "Ethiopia PDR", 62L,        "Forage products", "651",           2000
  )
  dm_eth <- tibble::tribble(
    ~year, ~area_code, ~ha,   ~yield_dm,
    1992L, 62L,        1000,  4.0,
    1993L, 238L,       900,   4.0,
    1993L, 178L,       100,   4.0
  )
  eth_out <- whep:::.combine_fodder(
    i_fodder_eth,
    .fodder_split_euadb_empty(),
    dm_eth,
    .fodder_split_items(),
    .fodder_split_biomass()
  )
  eth_92 <- dplyr::filter(eth_out, .data$year == 1992L)
  eth_93 <- dplyr::filter(eth_out, .data$year == 1993L)

  expect_setequal(unique(eth_93$area_code), c(178L, 238L))
  expect_true(all(eth_93$source == "DM_yield_estimate_predecessor_split"))
  expect_equal(
    sum(eth_93$value[eth_93$unit == "t"]),
    sum(eth_92$value[eth_92$unit == "t"])
  )
  expect_equal(
    sum(eth_93$value[eth_93$unit == "ha"]),
    sum(eth_92$value[eth_92$unit == "ha"])
  )
})

test_that(".collapse_yield_rows folds agreeing flags and drops conflicting ones", {
  df <- tibble::tribble(
    ~year, ~area_code, ~item_prod, ~item_prod_code, ~live_anim_code, ~unit, ~t, ~fu, ~yield_c, ~source, ~Multi_type, ~live_anim, ~flag_t, ~flag_fu,
    2010L, 203L, "Wheat", "15", NA_character_, "t_ha", 10, 5, 2, NA_character_, NA_character_, NA_character_, "A", "A",
    2010L, 203L, "Wheat", "15", NA_character_, "t_ha", 20, 10, 2, "FAOSTAT_prod", "Primary", NA_character_, NA_character_, "E",
    2010L, 203L, "Barley", "44", NA_character_, "t_ha", 5, 2, 2.5, "FAOSTAT_prod", NA_character_, NA_character_, NA_character_, NA_character_
  )
  out <- whep:::.collapse_yield_rows(df)
  wheat <- out[out$item_prod == "Wheat", ]
  barley <- out[out$item_prod == "Barley", ]

  expect_equal(wheat$t, 30)
  expect_equal(wheat$fu, 15)
  expect_equal(wheat$source, "FAOSTAT_prod")
  expect_equal(wheat$Multi_type, "Primary")
  expect_equal(wheat$flag_t, "A")
  expect_true(is.na(wheat$flag_fu))
  expect_true(is.na(barley$flag_t))
  expect_true(is.na(barley$flag_fu))
  expect_equal(names(out)[[1L]], "year")
})

test_that(".production_flag_lookup folds agreeing flags and ignores NAs", {
  df <- tibble::tribble(
    ~year, ~area, ~area_code, ~item_prod, ~item_prod_code, ~item_cbs, ~item_cbs_code, ~live_anim, ~live_anim_code, ~unit, ~fao_flag,
    2010L, "Spain", 203L, "Wheat", "15", "Wheat", 2511L, NA_character_, NA_character_, "tonnes", "A",
    2010L, "Spain", 203L, "Wheat", "15", "Wheat", 2511L, NA_character_, NA_character_, "tonnes", NA_character_,
    2010L, "Spain", 203L, "Barley", "44", "Barley", 2513L, NA_character_, NA_character_, "tonnes", "A",
    2010L, "Spain", 203L, "Barley", "44", "Barley", 2513L, NA_character_, NA_character_, "tonnes", "E",
    2010L, "Spain", 203L, "Oats", "75", "Oats", 2516L, NA_character_, NA_character_, "tonnes", NA_character_
  )
  out <- whep:::.production_flag_lookup(df)
  expect_equal(nrow(out), 1L)
  expect_equal(out$item_prod, "Wheat")
  expect_equal(out$fao_flag_folded, "A")

  no_flag <- whep:::.production_flag_lookup(dplyr::select(df, -fao_flag))
  expect_equal(nrow(no_flag), 0L)
  expect_true("fao_flag_folded" %in% names(no_flag))
})

test_that(".build_livestock_stocks carries .fao_stocks for slaughter share reuse", {
  n_reads <- 0L
  stub_stocks <- tibble::tibble(
    year = 2010L,
    area = "Spain",
    area_code = 203L,
    item_cbs_code = 1096L,
    item_cbs = "Horses",
    value = 100
  )
  testthat::local_mocked_bindings(
    .read_livestock_stocks = function(years = NULL) {
      n_reads <<- n_reads + 1L
      stub_stocks
    },
    .combine_livestock = function(...) {
      tibble::tibble(
        year = 2010L,
        area_code = 203L,
        item_cbs_code = 1096L,
        item_cbs = "Horses",
        value = 100,
        source_value = "Original"
      )
    },
    .package = "whep"
  )
  res <- suppressMessages(whep:::.build_livestock_stocks(NULL, years = 2010L))
  expect_equal(n_reads, 1L)
  expect_identical(attr(res, ".fao_stocks"), stub_stocks)
})

test_that(".combine_primary_raw and .collapse_yield_rows handle edge types cleanly", {
  fc <- tibble::tibble(
    year = 2010L,
    area_code = 203L,
    item_prod = "Wheat",
    item_prod_code = "15",
    unit = "t",
    value = 10,
    source = NA,
    fao_flag = factor("A")
  )
  fl <- fc[0L, ]
  res <- suppressMessages(whep:::.combine_primary_raw(fc, fl))
  expect_identical(res$source, "FAOSTAT_prod")
  expect_identical(res$fao_flag, "A")

  empty_y <- tibble::tibble(
    year = integer(),
    area_code = integer(),
    item_prod = character(),
    item_prod_code = character(),
    live_anim_code = character(),
    unit = character(),
    t = numeric(),
    fu = numeric(),
    yield_c = numeric(),
    source = character(),
    Multi_type = character(),
    live_anim = character(),
    flag_t = character(),
    flag_fu = character()
  )
  expect_no_warning(out_empty <- whep:::.collapse_yield_rows(empty_y))
  expect_equal(nrow(out_empty), 0L)
  expect_identical(out_empty$source, character())
})

# -- Policy 11 native polity_code migration & dead-code removal ----------------

test_that("dead .correct_tea() is removed while .correct_tea_final() remains", {
  ns <- asNamespace("whep")
  expect_false(exists(".correct_tea", envir = ns, inherits = FALSE))
  expect_true(exists(".correct_tea_final", envir = ns, inherits = FALSE))
})

test_that("multi-polity skeleton trimming prevents phantom out-of-span rows", {
  dt <- data.table::data.table(
    year = c(1988L, 1989L, 1990L, 1991L, 1988L, 1991L),
    polity_code = c(
      "DEU-1949-1990",
      "DEU-1949-1990",
      "DEU-1990-2025",
      "DEU-1990-2025",
      "ESP-1800-2025",
      "ESP-1800-2025"
    ),
    item_prod_code = rep("15", 6L),
    value = c(10, 11, 20, 21, 5, 6)
  )
  out <- whep:::.dt_complete_years(dt, c("polity_code", "item_prod_code"))
  west_yrs <- sort(out$year[out$polity_code == "DEU-1949-1990"])
  uni_yrs <- sort(out$year[out$polity_code == "DEU-1990-2025"])
  esp_yrs <- sort(out$year[out$polity_code == "ESP-1800-2025"])
  expect_identical(west_yrs, c(1988L, 1989L))
  expect_identical(uni_yrs, c(1990L, 1991L))
  expect_identical(esp_yrs, 1988L:1991L)
})

test_that("Policy 11 pipeline helpers work on native polity_code-only fixtures", {
  raw_pol <- tibble::tribble(
    ~year, ~area,   ~polity_code,    ~item_prod, ~item_prod_code, ~item_cbs, ~item_cbs_code, ~live_anim,    ~live_anim_code, ~unit,    ~value, ~source,        ~fao_flag,
    2010L, "Spain", "ESP-1800-2025", "Wheat",    "15",            "Wheat",   2511L,          NA_character_, NA_character_,   "tonnes", 6000,   "FAOSTAT_prod", "A",
    2010L, "Spain", "ESP-1800-2025", "Wheat",    "15",            "Wheat",   2511L,          NA_character_, NA_character_,   "ha",     2000,   "FAOSTAT_prod", "A",
    2011L, "Spain", "ESP-1800-2025", "Wheat",    "15",            "Wheat",   2511L,          NA_character_, NA_character_,   "tonnes", 6200,   "FAOSTAT_prod", "A",
    2011L, "Spain", "ESP-1800-2025", "Wheat",    "15",            "Wheat",   2511L,          NA_character_, NA_character_,   "ha",     2000,   "FAOSTAT_prod", "A"
  )
  out <- suppressMessages(build_primary_production(.raw_data = raw_pol))
  expect_true("polity_code" %in% names(out))
  expect_false(anyNA(out$polity_code))
  expect_identical(unique(out$polity_code), "ESP-1800-2025")
  expect_identical(out$polity_code, out$reporting_polity_code)
  expect_identical(unique(out$area_code), 203L)

  land_pol <- tibble::tibble(
    year = 2010L,
    area = "Spain",
    polity_code = "ESP-1800-2025",
    Land_Use = "pastr",
    Area_Mha = 5.0
  )
  grass <- suppressMessages(whep:::.build_grassland(land_pol))
  expect_identical(grass$polity_code, "ESP-1800-2025")
  expect_equal(grass$value, 5e6)
  expect_false("area_code" %in% names(grass))
})

test_that(".add_federation_land_rows resolves Yugoslavia year-aware and skips reachable polities", {
  land_1961 <- tibble::tibble(
    year = rep(1961L, 7L),
    iso3c = c("DEU", "HRV", "SVN", "BIH", "MKD", "SRB", "MNE"),
    polity_code = c(
      "DEU-1949-1990",
      "HRV-1992-2025",
      "SVN-1992-2025",
      "BIH-1992-2025",
      "MKD-1991-2025",
      "SRB-2008-2025",
      "MNE-2006-2025"
    ),
    area = c(
      "Germany",
      "Croatia",
      "Slovenia",
      "Bosnia and Herzegovina",
      "North Macedonia",
      "Serbia",
      "Montenegro"
    ),
    Land_Use = rep("c3ann", 7L),
    Area_Mha = c(8.0, 1.0, 0.5, 0.6, 0.4, 2.0, 0.2)
  )
  bridged <- suppressMessages(whep:::.add_federation_land_rows(
    land_1961,
    federation_land = "successor_union"
  ))
  # Germany is already reachable via DEU-1949-1990, so DEU-1990-2025 must NOT
  # be fabricated as a dissolved federation.
  expect_false("DEU-1990-2025" %in% bridged$polity_code)
  # Yugoslavia in 1961 must resolve year-aware to F248-1947-1991 (not 1991-1992).
  yug_rows <- bridged[bridged$polity_code == "F248-1947-1991", ]
  expect_equal(nrow(yug_rows), 1L)
  expect_equal(yug_rows$Area_Mha, 1.0 + 0.5 + 0.6 + 0.4 + 2.0 + 0.2)
  expect_false("F248-1991-1992" %in% bridged$polity_code)
})

# -- Post-1961 SSM gapfilling upgrade (Policies 7 & 8) -------------------------

test_that("build_primary_production validates gapfill_method", {
  expect_error(
    build_primary_production(example = TRUE, gapfill_method = "bogus"),
    "gapfill_method"
  )
})

test_that(".combine_fodder supports ssm_peer, ssm_proxy, and ssm_local while preserving observed rows", {
  yrs <- 2008L:2015L
  # Three OECD Europe peer polities (FRA, ITA, PRT; >= default peer_min_donors
  # = 3L) report through 2015 via EU AgriDB with sharp post-2012 growth; target
  # polity (ESP) reports FAOSTAT fodder only through 2012.
  i_fodder <- tibble::tibble(
    year = rep(2008L:2012L, 4L),
    polity_code = c(
      rep("ESP-1800-2025", 5L),
      rep("FRA-1919-2025", 5L),
      rep("ITA-1947-2025", 5L),
      rep("PRT-1800-2025", 5L)
    ),
    area = c(
      rep("Spain", 5L),
      rep("France", 5L),
      rep("Italy", 5L),
      rep("Portugal", 5L)
    ),
    item_prod = rep("Forage and silage, maize", 20L),
    item_prod_code = rep("636", 20L),
    value = c(
      1000,
      1020,
      1040,
      1060,
      1080,
      2000,
      2040,
      2080,
      2120,
      2160,
      1500,
      1530,
      1560,
      1590,
      1620,
      1200,
      1224,
      1248,
      1272,
      1296
    )
  )
  # EU AgriDB continues France, Italy, and Portugal in 2013-2015 with growth
  eu_yrs <- 2008L:2015L
  eu_mult <- c(1.0, 1.02, 1.04, 1.06, 1.08, 1.25, 1.40, 1.55)
  fodder_euadb <- dplyr::bind_rows(
    tibble::tibble(
      year = eu_yrs,
      polity_code = "FRA-1919-2025",
      area = "France",
      Name_Eurostat = "Green maize",
      Label = "Area",
      Unit = "Mha",
      value = 0.0002 * eu_mult
    ),
    tibble::tibble(
      year = eu_yrs,
      polity_code = "ITA-1947-2025",
      area = "Italy",
      Name_Eurostat = "Green maize",
      Label = "Area",
      Unit = "Mha",
      value = 0.00015 * eu_mult
    ),
    tibble::tibble(
      year = eu_yrs,
      polity_code = "PRT-1800-2025",
      area = "Portugal",
      Name_Eurostat = "Green maize",
      Label = "Area",
      Unit = "Mha",
      value = 0.00012 * eu_mult
    )
  )
  dm_yield <- tidyr::expand_grid(
    year = yrs,
    polity_code = c(
      "ESP-1800-2025",
      "FRA-1919-2025",
      "ITA-1947-2025",
      "PRT-1800-2025"
    )
  ) |>
    dplyr::mutate(
      ha = dplyr::if_else(
        polity_code == "ESP-1800-2025",
        1e6 *
          c(1.0, 1.02, 1.04, 1.06, 1.08, 1.30, 1.45, 1.60)[match(year, yrs)],
        1e6
      ),
      dm = ha * 2.5,
      yield_dm = 10
    )

  items_prod <- whep::items_prod_full
  biomass <- whep::biomass_coefs

  leg <- whep:::.combine_fodder(
    i_fodder,
    fodder_euadb,
    dm_yield,
    items_prod,
    biomass,
    gapfill_method = "legacy"
  )
  peer <- whep:::.combine_fodder(
    i_fodder,
    fodder_euadb,
    dm_yield,
    items_prod,
    biomass,
    gapfill_method = "ssm_peer"
  )
  prox <- whep:::.combine_fodder(
    i_fodder,
    fodder_euadb,
    dm_yield,
    items_prod,
    biomass,
    gapfill_method = "ssm_proxy"
  )
  loc <- whep:::.combine_fodder(
    i_fodder,
    fodder_euadb,
    dm_yield,
    items_prod,
    biomass,
    gapfill_method = "ssm_local"
  )

  # Policy 8: observed 2008-2012 Spain rows are bitwise unchanged across methods
  esp_obs_leg <- leg[leg$polity_code == "ESP-1800-2025" & leg$year <= 2012L, ]
  esp_obs_peer <- peer[
    peer$polity_code == "ESP-1800-2025" & peer$year <= 2012L,
  ]
  esp_obs_prox <- prox[
    prox$polity_code == "ESP-1800-2025" & prox$year <= 2012L,
  ]
  expect_equal(esp_obs_peer$value, esp_obs_leg$value, tolerance = 1e-12)
  expect_equal(esp_obs_prox$value, esp_obs_leg$value, tolerance = 1e-12)
  expect_true(all(is.na(esp_obs_peer$.backcast_sd_log)))

  # Post-2012 imputed Spain rows carry SSM provenance + positive sd_log and
  # respond to upward peer/proxy trajectories rather than flat carry-forward
  esp_tail_leg <- leg[
    leg$polity_code == "ESP-1800-2025" & leg$year > 2012L & leg$unit == "ha",
  ]
  esp_tail_peer <- peer[
    peer$polity_code == "ESP-1800-2025" & peer$year > 2012L & peer$unit == "ha",
  ]
  esp_tail_prox <- prox[
    prox$polity_code == "ESP-1800-2025" & prox$year > 2012L & prox$unit == "ha",
  ]
  esp_tail_loc <- loc[
    loc$polity_code == "ESP-1800-2025" & loc$year > 2012L & loc$unit == "ha",
  ]

  expect_identical(unique(esp_tail_peer$source), "DM_yield_estimate_ssm_peer")
  expect_identical(unique(esp_tail_prox$source), "DM_yield_estimate_ssm_proxy")
  expect_identical(unique(esp_tail_loc$source), "DM_yield_estimate_ssm_local")
  expect_true(all(
    is.finite(esp_tail_peer$.backcast_sd_log) &
      esp_tail_peer$.backcast_sd_log > 0
  ))
  expect_true(all(
    is.finite(esp_tail_prox$.backcast_sd_log) &
      esp_tail_prox$.backcast_sd_log > 0
  ))
  expect_true(
    esp_tail_peer$value[esp_tail_peer$year == 2015L] >
      esp_tail_leg$value[esp_tail_leg$year == 2015L]
  )
  expect_true(
    esp_tail_prox$value[esp_tail_prox$year == 2015L] >
      esp_tail_leg$value[esp_tail_leg$year == 2015L]
  )
})

test_that(".combine_livestock and .finalise_livestock support ssm_peer with Policy 8 fidelity", {
  yrs <- 1970L:2015L
  # >40 observations trigger gapfilling on missing years in .combine_livestock()
  esp_yrs <- setdiff(yrs, 2000L:2002L)
  trend <- exp(0.02 * (yrs - 1970L))
  fao_comb <- dplyr::bind_rows(
    tibble::tibble(
      year = esp_yrs,
      polity_code = "ESP-1800-2025",
      item_prod_code = "1096",
      element = "Stocks",
      unit = "Head",
      value = 1000 * trend[match(esp_yrs, yrs)]
    ),
    tibble::tibble(
      year = yrs,
      polity_code = "FRA-1919-2025",
      item_prod_code = "1096",
      element = "Stocks",
      unit = "Head",
      value = 2000 * trend
    )
  )
  fao_stocks <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    item_cbs = character(),
    value = numeric()
  )
  animals <- whep::animals_codes[whep::animals_codes$Item_Code == 1096L, ]
  liv_lu <- whep::liv_lu_coefs

  raw_leg <- whep:::.combine_livestock(
    fao_comb,
    fao_stocks,
    animals,
    gapfill_method = "legacy"
  )
  raw_ssm <- whep:::.combine_livestock(
    fao_comb,
    fao_stocks,
    animals,
    gapfill_method = "ssm_peer"
  )
  fin_ssm <- whep:::.finalise_livestock(raw_ssm, animals, liv_lu)

  # Policy 8: observed years match legacy bitwise
  obs_l <- raw_leg[
    raw_leg$polity_code == "ESP-1800-2025" & raw_leg$year %in% esp_yrs,
  ]
  obs_s <- raw_ssm[
    raw_ssm$polity_code == "ESP-1800-2025" & raw_ssm$year %in% esp_yrs,
  ]
  expect_equal(obs_s$value, obs_l$value, tolerance = 1e-12)

  # Imputed interior gap carries SSM_peer_stock source + finite sd_log on LU & heads
  gap_fin <- fin_ssm[
    fin_ssm$polity_code == "ESP-1800-2025" & fin_ssm$year %in% 2000L:2002L,
  ]
  expect_equal(nrow(gap_fin), 6L)
  expect_identical(unique(gap_fin$source), "SSM_peer_stock")
  expect_true(all(
    is.finite(gap_fin$.backcast_sd_log) & gap_fin$.backcast_sd_log > 0
  ))
  expect_identical(whep:::.prod_source_rank("SSM_peer_stock"), 7L)
  expect_lt(
    whep:::.prod_source_rank("SSM_peer_stock"),
    whep:::.prod_source_rank("fill_linear_historical")
  )
})

test_that(".compute_yields supports ssm_peer with provenance and Policy 8 fidelity", {
  yrs <- 2005L:2012L
  # Spain misses Wheat tonnage in 2009 while France reports every year
  esp_t_yrs <- setdiff(yrs, 2009L)
  primary_raw <- dplyr::bind_rows(
    tibble::tibble(
      year = yrs,
      polity_code = "ESP-1800-2025",
      item_prod = "Wheat",
      item_prod_code = "15",
      unit = "ha",
      value = 1000,
      source = "FAOSTAT_prod",
      fao_flag = "A"
    ),
    tibble::tibble(
      year = esp_t_yrs,
      polity_code = "ESP-1800-2025",
      item_prod = "Wheat",
      item_prod_code = "15",
      unit = "t",
      value = 3000 * (1 + 0.03 * (esp_t_yrs - 2005L)),
      source = "FAOSTAT_prod",
      fao_flag = "A"
    ),
    tibble::tibble(
      year = yrs,
      polity_code = "FRA-1919-2025",
      item_prod = "Wheat",
      item_prod_code = "15",
      unit = "ha",
      value = 5000,
      source = "FAOSTAT_prod",
      fao_flag = "A"
    ),
    tibble::tibble(
      year = yrs,
      polity_code = "FRA-1919-2025",
      item_prod = "Wheat",
      item_prod_code = "15",
      unit = "t",
      value = 35000 * (1 + 0.03 * (yrs - 2005L)),
      source = "FAOSTAT_prod",
      fao_flag = "A"
    )
  )
  cbs_empty <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    item_cbs = character(),
    t_cbs = numeric()
  )
  y_leg <- suppressMessages(whep:::.compute_yields(
    primary_raw,
    cbs_empty,
    gapfill_method = "legacy"
  ))
  y_ssm <- suppressMessages(whep:::.compute_yields(
    primary_raw,
    cbs_empty,
    gapfill_method = "ssm_peer"
  ))
  obs_l <- y_leg[y_leg$polity_code == "ESP-1800-2025" & y_leg$year != 2009L, ]
  obs_s <- y_ssm[y_ssm$polity_code == "ESP-1800-2025" & y_ssm$year != 2009L, ]
  expect_equal(obs_s$yield, obs_l$yield, tolerance = 1e-12)
  expect_equal(obs_s$t2, obs_l$t2, tolerance = 1e-12)

  gap_s <- y_ssm[y_ssm$polity_code == "ESP-1800-2025" & y_ssm$year == 2009L, ]
  expect_equal(nrow(gap_s), 1L)
  expect_identical(gap_s$source, "imputed_yield:SSM_peer")
  expect_true(is.finite(gap_s$.backcast_sd_log) && gap_s$.backcast_sd_log > 0)
  expect_true(is.finite(gap_s$t2) && gap_s$t2 > 0)
})

# -- Historical federation grassland (#1821) -----------------------------------

test_that(".build_grassland folds union grassland onto active unions and conserves world totals (#1821)", {
  yrs <- c(1961L, 1990L, 1991L, 1992L, 1993L, 1999L, 2000L, 2005L, 2006L)
  iso_mha <- tibble::tribble(
    ~ISO3, ~pastr, ~range,
    "RUS", 40.0,   41.0,
    "KAZ", 20.0,   151.0,
    "LVA", 0.7,    0.0,
    "HRV", 1.2,    0.0,
    "BIH", 0.8,    0.2,
    "SRB", 1.1,    0.3,
    "MNE", 0.3,    0.1,
    "CZE", 1.0,    0.0,
    "SVK", 0.9,    0.0,
    "BEL", 0.7,    0.0,
    "LUX", 0.1,    0.0,
    "ETH", 10.0,   11.0,
    "ERI", 1.0,    2.0,
    "SDN", 15.0,   25.0,
    "SSD", 5.0,    17.0
  )
  fake_luh2 <- tidyr::crossing(year = yrs, iso_mha) |>
    tidyr::pivot_longer(
      cols = c("pastr", "range"),
      names_to = "Land_Use",
      values_to = "Area_Mha"
    ) |>
    dplyr::mutate(C_stock_Tg = 0) |>
    dplyr::rename(Year = year)

  testthat::local_mocked_bindings(
    .read_input = function(name, years = NULL, year_col = NULL, ...) {
      dt <- data.table::as.data.table(fake_luh2)
      if (!is.null(years)) dt[Year %in% years] else dt
    }
  )

  land <- suppressMessages(suppressWarnings(
    whep:::.read_land_areas(years = yrs)
  ))
  land_before <- data.table::copy(land)
  grass <- suppressMessages(whep:::.build_grassland(land))
  # Input land_areas must not be mutated by reference.
  expect_identical(land, land_before)

  # Survives .filter_dissolved_countries() without losing CSK, BLX, Baltics,
  # or HRV grassland.
  grass_fix <- suppressMessages(whep:::.filter_dissolved_countries(grass))
  grass_sum <- tibble::as_tibble(grass_fix) |>
    dplyr::summarise(
      mha = sum(.data$value) / 1e6,
      .by = c("year", "polity_code", "area_code")
    )

  # Exact world grassland conservation in every year (zero dropped, zero
  # double-counted).
  expected_world <- sum(iso_mha$pastr + iso_mha$range)
  world_by_yr <- grass_sum |>
    dplyr::summarise(total_mha = sum(.data$mha), .by = "year") |>
    dplyr::arrange(.data$year)
  expect_equal(world_by_yr$total_mha, rep(expected_world, length(yrs)))

  val_at <- function(yr, pol) {
    v <- grass_sum$mha[grass_sum$year == yr & grass_sum$polity_code == pol]
    if (length(v) == 0L) 0 else sum(v)
  }

  # USSR (RUS + KAZ + LVA = 252.7 Mha) in 1961, 1990, 1991; split from 1992.
  for (yr in c(1961L, 1990L, 1991L)) {
    expect_equal(val_at(yr, "F228-1945-1991"), 252.7)
    expect_equal(val_at(yr, "RUS-1991-2014"), 0)
    expect_equal(val_at(yr, "KAZ-1991-2025"), 0)
    expect_equal(val_at(yr, "LVA-1991-2025"), 0)
  }
  expect_equal(val_at(1992L, "F228-1945-1991"), 0)
  expect_equal(val_at(1992L, "RUS-1991-2014"), 81.0)
  expect_equal(val_at(1992L, "KAZ-1991-2025"), 171.0)
  expect_equal(val_at(1992L, "LVA-1991-2025"), 0.7)

  # Yugoslav SFR (HRV + BIH + SRB + MNE = 4.0 Mha):
  # 1961 and 1990 map to F248-1947-1991; 1991 maps to F248-1991-1992.
  for (yr in c(1961L, 1990L)) {
    expect_equal(val_at(yr, "F248-1947-1991"), 4.0)
    expect_equal(val_at(yr, "HRV-1992-2025"), 0)
    expect_equal(val_at(yr, "BIH-1992-2025"), 0)
    expect_equal(val_at(yr, "SRB-XK-2006-2008"), 0)
    expect_equal(val_at(yr, "MNE-2006-2025"), 0)
  }
  expect_equal(val_at(1991L, "F248-1991-1992"), 4.0)
  expect_equal(val_at(1991L, "F248-1947-1991"), 0)

  # Serbia and Montenegro (SRB + MNE = 1.8 Mha): 1992-1998 -> SCG-1992-2006,
  # 1999-2005 -> SCG-XK-1999-2006, 2006+ -> SRB + MNE independent.
  expect_equal(val_at(1992L, "SCG-1992-2006"), 1.8)
  expect_equal(val_at(1992L, "HRV-1992-2025"), 1.2)
  expect_equal(val_at(1992L, "BIH-1992-2025"), 1.0)
  expect_equal(val_at(1992L, "SRB-XK-2006-2008"), 0)
  expect_equal(val_at(1992L, "MNE-2006-2025"), 0)
  for (yr in c(1999L, 2000L, 2005L)) {
    expect_equal(val_at(yr, "SCG-XK-1999-2006"), 1.8)
    expect_equal(val_at(yr, "SRB-XK-2006-2008"), 0)
    expect_equal(val_at(yr, "MNE-2006-2025"), 0)
  }
  expect_equal(val_at(2006L, "SCG-XK-1999-2006"), 0)
  expect_equal(val_at(2006L, "SRB-XK-2006-2008"), 1.4)
  expect_equal(val_at(2006L, "MNE-2006-2025"), 0.4)

  # Czechoslovakia (CZE + SVK = 1.9 Mha) in <=1992, split from 1993.
  for (yr in c(1961L, 1990L, 1992L)) {
    expect_equal(val_at(yr, "F51-1947-1993"), 1.9)
    expect_equal(val_at(yr, "CZE-1993-2025"), 0)
    expect_equal(val_at(yr, "SVK-1993-2025"), 0)
  }
  expect_equal(val_at(1993L, "F51-1947-1993"), 0)
  expect_equal(val_at(1993L, "CZE-1993-2025"), 1.0)
  expect_equal(val_at(1993L, "SVK-1993-2025"), 0.9)

  # Belgium-Luxembourg (BEL + LUX = 0.8 Mha) in <=1999, split from 2000.
  for (yr in c(1961L, 1990L, 1999L)) {
    expect_equal(val_at(yr, "BLX-1850-1999"), 0.8)
    expect_equal(val_at(yr, "BEL-1831-2025"), 0)
    expect_equal(val_at(yr, "LUX-1839-2025"), 0)
  }
  expect_equal(val_at(2000L, "BLX-1850-1999"), 0)
  expect_equal(val_at(2000L, "BEL-1831-2025"), 0.7)
  expect_equal(val_at(2000L, "LUX-1839-2025"), 0.1)

  # Ethiopia PDR (24.0 Mha <=1992) and Sudan former (62.0 Mha <=2011) preserved.
  expect_equal(val_at(1992L, "ETH-1952-1993"), 24.0)
  expect_equal(val_at(1993L, "ETH-1993-2025"), 21.0)
  expect_equal(val_at(1993L, "ERI-1993-2025"), 3.0)
  expect_equal(val_at(2005L, "SUD-1956-2011"), 62.0)
})

test_that(".build_grassland handles pre-1961, single-year, and polity_code-only inputs (#1821)", {
  fake_luh2 <- tibble::tribble(
    ~ISO3, ~Year, ~Land_Use, ~Area_Mha, ~C_stock_Tg,
    "CZE", 1931L, "pastr",   1.0,       0,
    "SVK", 1931L, "pastr",   0.8,       0,
    "SRB", 1931L, "pastr",   1.2,       0,
    "MNE", 1931L, "pastr",   0.3,       0,
    "ETH", 1931L, "pastr",   10.0,      0,
    "ERI", 1931L, "pastr",   2.0,       0,
    "CZE", 2000L, "pastr",   1.0,       0,
    "SVK", 2000L, "pastr",   0.8,       0,
    "SRB", 2000L, "pastr",   1.2,       0,
    "MNE", 2000L, "pastr",   0.3,       0,
    "ETH", 2000L, "pastr",   10.0,      0,
    "ERI", 2000L, "pastr",   2.0,       0
  )
  testthat::local_mocked_bindings(
    .read_input = function(name, years = NULL, year_col = NULL, ...) {
      dt <- data.table::as.data.table(fake_luh2)
      if (!is.null(years)) dt[Year %in% years] else dt
    }
  )

  # Single pre-1961 year: SRB+MNE fold into Yugoslav SFR, never SCG.
  g_1931 <- suppressMessages(whep:::.build_grassland(
    suppressMessages(suppressWarnings(whep:::.read_land_areas(years = 1931L)))
  ))
  expect_setequal(
    g_1931$polity_code,
    c("F51-1947-1993", "F248-1947-1991", "ETH-1952-1993")
  )
  expect_equal(g_1931$value[g_1931$polity_code == "F51-1947-1993"], 1.8e6)
  expect_equal(g_1931$value[g_1931$polity_code == "F248-1947-1991"], 1.5e6)
  expect_equal(g_1931$value[g_1931$polity_code == "ETH-1952-1993"], 12.0e6)

  # Single year 2000: CSK/ETH stay split; SRB+MNE fold onto SCG-XK-1999-2006.
  g_2000 <- suppressMessages(whep:::.build_grassland(
    suppressMessages(suppressWarnings(whep:::.read_land_areas(years = 2000L)))
  ))
  expect_setequal(
    g_2000$polity_code,
    c(
      "CZE-1993-2025",
      "SVK-1993-2025",
      "SCG-XK-1999-2006",
      "ETH-1993-2025",
      "ERI-1993-2025"
    )
  )
  expect_equal(g_2000$value[g_2000$polity_code == "SCG-XK-1999-2006"], 1.5e6)

  # Native polity_code-only fixture (no iso3c, no area_code).
  land_pol_only <- tibble::tribble(
    ~year, ~area,      ~polity_code,    ~Land_Use, ~Area_Mha,
    1961L, "Czechia",  "CZE-1993-2025", "pastr",   1.0,
    1961L, "Slovakia", "SVK-1993-2025", "pastr",   0.8
  )
  g_pol <- suppressMessages(whep:::.build_grassland(land_pol_only))
  expect_identical(g_pol$polity_code, "F51-1947-1993")
  expect_equal(g_pol$value, 1.8e6)
  expect_false("area_code" %in% names(g_pol))
})

# -- EU AgriDB expired aggregate handling (#1830) ------------------------------

test_that(".read_fodder_euadb silently drops expired aggregates when members report (#1830)", {
  fake_pin <- tibble::tribble(
    ~Region, ~Crop,   ~Year, ~Value, ~Label,           ~Unit,
    "BE_LU", "G3000", 1999L, 0.30,   "Harvested area", "Mha",
    "BE_LU", "G3000", 2000L, 0.31,   "Harvested area", "Mha",
    "BE",    "G3000", 2000L, 0.25,   "Harvested area", "Mha",
    "LU",    "G3000", 2000L, 0.06,   "Harvested area", "Mha",
    "CZ_SK", "G3000", 1992L, 0.50,   "Harvested area", "Mha",
    "CZ_SK", "G3000", 1993L, 0.48,   "Harvested area", "Mha",
    "CZ",    "G3000", 1993L, 0.30,   "Harvested area", "Mha",
    "SK",    "G3000", 1993L, 0.18,   "Harvested area", "Mha"
  )
  testthat::local_mocked_bindings(
    .read_input = function(...) fake_pin
  )

  expect_no_warning(res <- whep:::.read_fodder_euadb())
  expect_false(anyNA(res$polity_code))
  expect_setequal(
    paste(res$year, res$polity_code),
    c(
      "1999 BLX-1850-1999",
      "2000 BEL-1831-2025",
      "2000 LUX-1839-2025",
      "1992 F51-1947-1993",
      "1993 CZE-1993-2025",
      "1993 SVK-1993-2025"
    )
  )
})

test_that(".read_fodder_euadb warns with years when a mapped adb_region has no live polity and members do not report (#1830)", {
  fake_pin <- tibble::tribble(
    ~Region, ~Crop,   ~Year, ~Value, ~Label,           ~Unit,
    "BE_LU", "G3000", 2000L, 0.31,   "Harvested area", "Mha",
    "BE_LU", "G3000", 2002L, 0.29,   "Harvested area", "Mha",
    "BE",    "G3000", 2000L, 0.25,   "Harvested area", "Mha"
  )
  testthat::local_mocked_bindings(
    .read_input = function(...) fake_pin
  )

  msg <- NULL
  res <- withCallingHandlers(
    whep:::.read_fodder_euadb(),
    warning = function(w) {
      msg <<- c(msg, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(msg, 1L)
  expect_match(msg, "BE_LU")
  expect_match(msg, "2000")
  expect_match(msg, "2002")
  expect_false(grepl("Add the key", msg, fixed = TRUE))
  expect_equal(sum(is.na(res$polity_code)), 2L)
})

test_that(".warn_unmapped_adb_regions distinguishes out-of-span mapped keys from unmapped keys (#1830)", {
  out_of_span <- tibble::tribble(
    ~adb_region, ~year, ~polity_code,
    "BE_LU",     2000L, NA_character_,
    "BE_LU",     2001L, NA_character_,
    "FR",        2000L, "FRA-1919-2025"
  )
  expect_warning(
    res_oos <- whep:::.warn_unmapped_adb_regions(out_of_span),
    class = "whep_warn_out_of_span_adb_region"
  )
  expect_identical(res_oos, out_of_span)

  unmapped <- tibble::tribble(
    ~adb_region, ~year, ~polity_code,
    "ZZ",        2000L, NA_character_,
    "FR",        2000L, "FRA-1919-2025"
  )
  expect_warning(
    res_unm <- whep:::.warn_unmapped_adb_regions(unmapped),
    class = "whep_warn_unmapped_adb_region"
  )
  expect_warning(
    whep:::.warn_unmapped_adb_regions(unmapped),
    "Add the key"
  )
  expect_identical(res_unm, unmapped)
})

test_that(".historical_land_wide and .extend_historical back-cast overlap-layer polities cleanly (#874)", {
  support <- tibble::tribble(
    ~polity_code,      ~lon, ~lat, ~polity_area_ha, ~cell_area_ha, ~support_role,
    "BEL-1831-2025",   0.25, 0.25,  70,             100,           "partition",
    "LUX-1839-2025",   0.25, 0.25,  30,             100,           "partition",
    "BLX-1850-1999",   0.25, 0.25, 100,             100,           "overlap",
    "PAK-1949-1971",   0.75, 0.25, 100,             100,           "partition",
    "PAK-WP-1949-1971", 0.75, 0.25,  75,             100,           "overlap",
    "MKY-1918-1962",   1.25, 0.25,  60,             100,           "partition",
    "ADE-1839-1967",   1.25, 0.25,  40,             100,           "partition",
    "F249-1918-1990",  1.25, 0.25, 100,             100,           "overlap"
  )
  cell_areas <- tidyr::expand_grid(
    year = 1959L:1961L,
    lon = c(0.25, 0.75, 1.25),
    land_use = c("cropland", "grassland")
  ) |>
    dplyr::mutate(
      lat = 0.25,
      area_ha = dplyr::case_when(
        .data$year == 1959L ~ 8e5,
        .data$year == 1960L ~ 9e5,
        TRUE ~ 1e6
      )
    )
  pa <- tidyr::expand_grid(
    year = 1959L:1961L,
    polity_code = c(
      "BEL-1831-2025",
      "LUX-1839-2025",
      "BLX-1850-1999",
      "PAK-1949-1971",
      "PAK-WP-1949-1971",
      "MKY-1918-1962",
      "ADE-1839-1967",
      "F249-1918-1990"
    )
  )
  hist_land <- whep::build_historical_land_areas(
    years = 1959L:1961L,
    data = list(polity_areas = pa, support = support, cell_areas = cell_areas)
  )

  # .historical_land_wide() validates overlap polities with zero drift warnings.
  testthat::local_mocked_bindings(
    .read_input = function(...) hist_land,
    .package = "whep"
  )
  expect_no_warning(
    lw <- whep:::.historical_land_wide("historical_polity", 1959L:1961L)
  )
  expect_true(all(
    c("BLX-1850-1999", "PAK-WP-1949-1971", "F249-1918-1990") %in% lw$polity_code
  ))

  primary_1961 <- tibble::tribble(
    ~year, ~polity_code,       ~area,                ~item_prod, ~item_prod_code,
    ~item_cbs,          ~item_cbs_code, ~live_anim,    ~live_anim_code,
    ~unit, ~value, ~source,
    1961L, "BLX-1850-1999",    "Belgium-Luxembourg", "Wheat",    15L,
    "Wheat and products", 2511L,        NA_character_, NA_integer_,
    "ha",  1000,   "FAOSTAT_prod",
    1961L, "PAK-WP-1949-1971", "Pakistan",           "Wheat",    15L,
    "Wheat and products", 2511L,        NA_character_, NA_integer_,
    "ha",  2000,   "FAOSTAT_prod",
    1961L, "F249-1918-1990",   "Yemen",              "Wheat",    15L,
    "Wheat and products", 2511L,        NA_character_, NA_integer_,
    "ha",  500,    "FAOSTAT_prod"
  )
  dummy_land_areas <- tibble::tibble(
    year = 1959L:1961L,
    polity_code = "ESP-1800-2025",
    iso3c = "ESP",
    area = "Spain",
    Land_Use = "c3ann",
    Area_Mha = 1
  )
  expect_no_warning(
    ext <- whep:::.extend_historical(
      primary_raw2 = primary_1961,
      years_df = tibble::tibble(year = 1959L:1961L),
      land_areas = dummy_land_areas,
      federation_land = "none",
      land_wide = lw,
      backcast_method = "legacy"
    )
  )
  blx_59 <- dplyr::filter(
    ext,
    .data$polity_code == "BLX-1850-1999",
    .data$year == 1959L
  )
  pak_59 <- dplyr::filter(
    ext,
    .data$polity_code == "PAK-WP-1949-1971",
    .data$year == 1959L
  )
  yem_59 <- dplyr::filter(
    ext,
    .data$polity_code == "F249-1918-1990",
    .data$year == 1959L
  )
  expect_equal(blx_59$value, 800, tolerance = 1e-9)
  expect_equal(pak_59$value, 1600, tolerance = 1e-9)
  expect_equal(yem_59$value, 400, tolerance = 1e-9)
  expect_equal(
    c(blx_59$source, pak_59$source, yem_59$source),
    rep("LUH2_polity_cropland", 3L)
  )
})

# -- Scoped yield chain exact parity (whep#1082) -------------------------------

test_that(".bounding_anchors_dt keeps only nearest non-NA prev and next anchors", {
  dt <- data.table::data.table(
    grp = c(
      rep("both", 7L),
      rep("left_only", 3L),
      rep("right_only", 3L),
      rep("all_na", 3L)
    ),
    year = c(
      1970L,
      1985L,
      2005L,
      2010L,
      2015L,
      2020L,
      2022L,
      1975L,
      1995L,
      2010L,
      2010L,
      2018L,
      2022L,
      1980L,
      2010L,
      2020L
    ),
    val = c(
      1,
      2,
      NA,
      99,
      NA,
      5,
      6,
      10,
      20,
      NA,
      NA,
      30,
      40,
      NA,
      NA,
      NA
    )
  )

  got <- whep:::.bounding_anchors_dt(dt, "val", "grp", 2007L, 2013L)
  data.table::setorderv(got, c("grp", "year"))

  # "both": skips NA at 2005 and 2015, keeps 1985 (left) and 2020 (right).
  expect_equal(
    got$grp,
    c("both", "both", "left_only", "right_only")
  )
  expect_equal(got$year, c(1985L, 2020L, 1995L, 2018L))
  expect_equal(got$val, c(2, 5, 20, 30))

  empty <- whep:::.bounding_anchors_dt(dt[0L], "val", "grp", 2007L, 2013L)
  expect_equal(nrow(empty), 0L)
  expect_equal(names(empty), c("grp", "year", "val"))
})

test_that(".is_blank_chr agrees with base trimws across edge cases", {
  cases <- list(
    character(0L),
    c("ESP-1975-2025", "FRA-1945-2025"),
    c("ESP-1975-2025", NA_character_, "", "   ", "\t\n", "USA-1959-2025"),
    c(NA_character_, NA_character_),
    c("", " ")
  )
  for (x in cases) {
    expected <- is.na(x) | !nzchar(trimws(x))
    expect_identical(whep:::.is_blank_chr(x), expected)
  }
})

test_that(".compute_yields(target_years) matches unscoped across decade gaps", {
  # Exercises all four cross-year mechanisms simultaneously on a 2007:2013
  # target window with anchors spanning 1970-2022 (multi-decade gaps):
  # 1. Crop yield_c bridged across 50 years (1970 -> 2020) and carried forward.
  # 2. Livestock t_LU/t_head (#834/#666): duck meat/eggs bridged from 1975 and
  #    2022 while 2010 has only stocks, plus a third country in u_nest entering
  #    the global yield denominator.
  # 3. yield_glo filled from off-window years (Barley observed only 1980/2020).
  # 4. prod_cbs_ratio bridged across 1975 -> 2021 to trigger imputed_cbs_ratio.
  # 5. Double products (Seed cotton / Cotton lint / Cotton seed).
  primary_raw <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod,                                     ~item_prod_code, ~unit,   ~value, ~source,        ~fao_flag,
    # 1. Wheat (15): ESP has yield anchors at 1970 (2 t/ha) and 2020 (7 t/ha);
    #    in 2010 only tonnes is reported -> fu2 imputed from 50-yr bridge.
    1970L, "ESP-1975-2025", "Wheat",                                        "15",            "ha",    100,    "FAOSTAT_prod", "A",
    1970L, "ESP-1975-2025", "Wheat",                                        "15",            "t",     200,    "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Wheat",                                        "15",            "t",     600,    "FAOSTAT_prod", "E",
    2020L, "ESP-1975-2025", "Wheat",                                        "15",            "ha",    100,    "FAOSTAT_prod", "A",
    2020L, "ESP-1975-2025", "Wheat",                                        "15",            "t",     700,    "FAOSTAT_prod", "A",
    #    FRA has carry-forward only from 1975 (3 t/ha); 2010 has only ha.
    1975L, "FRA-1945-2025", "Wheat",                                        "15",            "ha",    50,     "FAOSTAT_prod", "A",
    1975L, "FRA-1945-2025", "Wheat",                                        "15",            "t",     150,    "FAOSTAT_prod", "A",
    2010L, "FRA-1945-2025", "Wheat",                                        "15",            "ha",    80,     "FAOSTAT_prod", "A",
    # 2. Ducks (1068) + duck meat (1069) + other eggs (1091):
    #    ESP anchors at 1975 and 2022 only; 2010 has stocks only.
    1975L, "ESP-1975-2025", "Ducks",                                        "1068",          "LU",    10,     "FAOSTAT_prod", NA_character_,
    1975L, "ESP-1975-2025", "Ducks",                                        "1068",          "heads", 1000,   "FAOSTAT_prod", NA_character_,
    1975L, "ESP-1975-2025", "Meat of ducks, fresh or chilled",              "1069",          "t",     20,     "FAOSTAT_prod", "A",
    1975L, "ESP-1975-2025", "Eggs from other birds in shell, fresh, n.e.c.","1091",          "t",     5,      "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Ducks",                                        "1068",          "LU",    15,     "FAOSTAT_prod", NA_character_,
    2010L, "ESP-1975-2025", "Ducks",                                        "1068",          "heads", 1500,   "FAOSTAT_prod", NA_character_,
    2022L, "ESP-1975-2025", "Ducks",                                        "1068",          "LU",    20,     "FAOSTAT_prod", NA_character_,
    2022L, "ESP-1975-2025", "Ducks",                                        "1068",          "heads", 2000,   "FAOSTAT_prod", NA_character_,
    2022L, "ESP-1975-2025", "Meat of ducks, fresh or chilled",              "1069",          "t",     80,     "FAOSTAT_prod", "A",
    2022L, "ESP-1975-2025", "Eggs from other birds in shell, fresh, n.e.c.","1091",          "t",     30,     "FAOSTAT_prod", "A",
    #    FRA has stocks in 2010 and duck eggs only in 1980 (enters u_nest +
    #    global denominator at 2010 and falls through to yield_glo if no anchor).
    1980L, "FRA-1945-2025", "Ducks",                                        "1068",          "LU",    5,      "FAOSTAT_prod", NA_character_,
    1980L, "FRA-1945-2025", "Ducks",                                        "1068",          "heads", 500,    "FAOSTAT_prod", NA_character_,
    1980L, "FRA-1945-2025", "Meat of ducks, fresh or chilled",              "1069",          "t",     15,     "FAOSTAT_prod", "A",
    2010L, "FRA-1945-2025", "Ducks",                                        "1068",          "LU",    8,      "FAOSTAT_prod", NA_character_,
    2010L, "FRA-1945-2025", "Ducks",                                        "1068",          "heads", 800,    "FAOSTAT_prod", NA_character_,
    #    DEU has stocks + duck meat in 2010 (global numerator + denominator).
    2010L, "DEU-1990-2025", "Ducks",                                        "1068",          "LU",    12,     "FAOSTAT_prod", NA_character_,
    2010L, "DEU-1990-2025", "Ducks",                                        "1068",          "heads", 1200,   "FAOSTAT_prod", NA_character_,
    2010L, "DEU-1990-2025", "Meat of ducks, fresh or chilled",              "1069",          "t",     36,     "FAOSTAT_prod", "A",
    # 3. Barley (44): global yield observed only in 1980 & 2020, missing in 2010.
    1980L, "FRA-1945-2025", "Barley",                                       "44",            "ha",    100,    "FAOSTAT_prod", "A",
    1980L, "FRA-1945-2025", "Barley",                                       "44",            "t",     300,    "FAOSTAT_prod", "A",
    2020L, "FRA-1945-2025", "Barley",                                       "44",            "ha",    100,    "FAOSTAT_prod", "A",
    2020L, "FRA-1945-2025", "Barley",                                       "44",            "t",     500,    "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Barley",                                       "44",            "ha",    40,     "FAOSTAT_prod", "E",
    # 4. Maize (56): CBS ratio bridged from 1975 (0.5) & 2021 (0.8) to 2010
    #    where neither t nor ha is reported, only t_cbs -> imputed_cbs_ratio.
    1975L, "ESP-1975-2025", "Maize (corn)",                                 "56",            "ha",    10,     "FAOSTAT_prod", "A",
    1975L, "ESP-1975-2025", "Maize (corn)",                                 "56",            "t",     50,     "FAOSTAT_prod", "A",
    2021L, "ESP-1975-2025", "Maize (corn)",                                 "56",            "ha",    20,     "FAOSTAT_prod", "A",
    2021L, "ESP-1975-2025", "Maize (corn)",                                 "56",            "t",     160,    "FAOSTAT_prod", "A",
    # 5. Double products (Seed cotton / Cotton lint / Cotton seed).
    1975L, "ESP-1975-2025", "Seed cotton, unginned",                        "328",           "ha",    50,     "FAOSTAT_prod", "A",
    1975L, "ESP-1975-2025", "Cotton lint, ginned",                          "767",           "t",     30,     "FAOSTAT_prod", "A",
    1975L, "ESP-1975-2025", "Cotton seed",                                  "329",           "t",     60,     "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Seed cotton, unginned",                        "328",           "ha",    40,     "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Cotton lint, ginned",                          "767",           "t",     28,     "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Cotton seed",                                  "329",           "t",     56,     "FAOSTAT_prod", "A"
  )

  cbs_prod_raw <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_cbs,           ~t_cbs,
    1975L, "ESP-1975-2025", 2514,           "Maize and products", 100,
    2010L, "ESP-1975-2025", 2514,           "Maize and products", 200,
    2021L, "ESP-1975-2025", 2514,           "Maize and products", 200,
    2010L, "ESP-1975-2025", 2511,           "Wheat and products", 600
  )

  target_years <- 2007L:2013L
  unscoped <- suppressMessages(
    whep:::.compute_yields(primary_raw, cbs_prod_raw)
  ) |>
    dplyr::filter(.data$year %in% target_years)
  scoped <- suppressMessages(
    whep:::.compute_yields(
      primary_raw,
      cbs_prod_raw,
      target_years = target_years
    )
  )

  expect_identical(names(scoped), names(unscoped))
  expect_identical(nrow(scoped), nrow(unscoped))
  expect_identical(scoped, unscoped)

  # Verify the bridged Maize CBS-ratio imputation actually happened at 2010.
  maize_2010 <- dplyr::filter(
    scoped,
    .data$year == 2010L,
    .data$item_prod_code == "56"
  )
  expect_equal(nrow(maize_2010), 1L)
  expect_equal(maize_2010$source, "imputed_cbs_ratio")
  expected_ratio <- 0.5 + (0.8 - 0.5) * ((2010 - 1975) / (2021 - 1975))
  expect_equal(maize_2010$t2, 200 * expected_ratio)

  # Verify the 50-year bridged Wheat yield at 2010.
  wheat_esp_2010 <- dplyr::filter(
    scoped,
    .data$year == 2010L,
    .data$polity_code == "ESP-1975-2025",
    .data$item_prod_code == "15"
  )
  expect_equal(wheat_esp_2010$yield_c, 2 + (7 - 2) * (40 / 50))

  # Verify the 47-year bridged Duck meat t_LU yield at 2010.
  duck_esp_2010 <- dplyr::filter(
    scoped,
    .data$year == 2010L,
    .data$polity_code == "ESP-1975-2025",
    .data$item_prod_code == "1069",
    .data$unit == "t_LU"
  )
  expect_equal(
    duck_esp_2010$yield_c,
    2 + (4 - 2) * ((2010 - 1975) / (2022 - 1975))
  )

  # Verify Barley 2010 picked up the off-window interpolated global yield.
  barley_esp_2010 <- dplyr::filter(
    scoped,
    .data$year == 2010L,
    .data$polity_code == "ESP-1975-2025",
    .data$item_prod_code == "44"
  )
  expect_equal(
    barley_esp_2010$yield_glo,
    3 + (5 - 3) * ((2010 - 1980) / (2020 - 1980))
  )
  expect_equal(barley_esp_2010$t2, 40 * barley_esp_2010$yield_glo)
})

test_that(".compute_yields handles non-contiguous target_years and empty input", {
  empty_pr <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    item_prod = character(0L),
    item_prod_code = character(0L),
    unit = character(0L),
    value = numeric(0L),
    source = character(0L),
    fao_flag = character(0L)
  )
  empty_cbs <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    item_cbs_code = numeric(0L),
    item_cbs = character(0L),
    t_cbs = numeric(0L)
  )
  unscoped_empty <- suppressMessages(
    whep:::.compute_yields(empty_pr, empty_cbs)
  )
  scoped_empty <- suppressMessages(
    whep:::.compute_yields(empty_pr, empty_cbs, target_years = 2007L:2013L)
  )
  expect_equal(nrow(scoped_empty), 0L)
  expect_identical(names(scoped_empty), names(unscoped_empty))

  # Non-contiguous target_years falls back cleanly to the unscoped path.
  tiny_pr <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod, ~item_prod_code, ~unit, ~value, ~source,        ~fao_flag,
    1990L, "ESP-1975-2025", "Wheat",    "15",            "ha",  10,     "FAOSTAT_prod", "A",
    1990L, "ESP-1975-2025", "Wheat",    "15",            "t",   20,     "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Wheat",    "15",            "ha",  10,     "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Wheat",    "15",            "t",   40,     "FAOSTAT_prod", "A"
  )
  # Contiguous target_years with no double-product items still preserves schema.
  contig_no_dbl <- suppressMessages(
    whep:::.compute_yields(
      tiny_pr,
      empty_cbs,
      target_years = 2008L:2012L
    )
  )
  expect_identical(
    contig_no_dbl,
    suppressMessages(whep:::.compute_yields(tiny_pr, empty_cbs)) |>
      dplyr::filter(.data$year %in% 2008L:2012L)
  )

  non_contig <- suppressMessages(
    whep:::.compute_yields(
      tiny_pr,
      empty_cbs,
      target_years = c(1990L, 2010L)
    )
  )
  expect_identical(
    non_contig,
    suppressMessages(whep:::.compute_yields(tiny_pr, empty_cbs))
  )
})

test_that(".read_production passes target_years only for scoped builds", {
  scoped_seen <- .run_stubbed_read_production(2010, 2010)$seen
  full_seen <- .run_stubbed_read_production(1850, 2023)$seen

  expect_equal(scoped_seen$yield_target, 2007L:2013L)
  expect_null(full_seen$yield_target)
})

test_that(".dedup_production fast path and duplicate subset preserve order and ranking", {
  unique_df <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~source,        ~value,
    2010L, "ESP-1975-2025", "15",            "tonnes", "FAOSTAT_prod", 200,
    2005L, "ESP-1975-2025", "15",            "tonnes", "FAOSTAT_prod", 100
  )
  out_u <- whep:::.dedup_production(unique_df)
  expect_identical(out_u, unique_df)

  # Without polity_code column, resolved helper column must not leak back out.
  legacy_df <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit,    ~source,        ~value,
    2010L, 203L,       "15",            "tonnes", "FAOSTAT_prod", 200,
    2005L, 203L,       "15",            "tonnes", "FAOSTAT_prod", 100
  )
  out_leg <- whep:::.dedup_production(legacy_df)
  expect_false("polity_code" %in% names(out_leg))
  expect_identical(out_leg, legacy_df)

  # Duplicate keys keep best-ranked source and preserve original survivor order.
  dup_df <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~source,        ~value,
    2012L, "ESP-1975-2025", "27",            "tonnes", "FAOSTAT_prod", 50,
    2010L, "ESP-1975-2025", "15",            "tonnes", "FAOSTAT_CBS",  190,
    2008L, "ESP-1975-2025", "56",            "tonnes", "FAOSTAT_prod", 30,
    2010L, "ESP-1975-2025", "15",            "tonnes", "FAOSTAT_prod", 200
  )
  out_d <- whep:::.dedup_production(dup_df)
  expect_equal(out_d$year, c(2012L, 2008L, 2010L))
  expect_equal(out_d$value, c(50, 30, 200))
  expect_equal(out_d$source, c("FAOSTAT_prod", "FAOSTAT_prod", "FAOSTAT_prod"))
})

test_that(".prod_ensure_polity with .copy = FALSE never mutates caller polity_code", {
  dt <- data.table::data.table(
    year = c(2010L, 2010L),
    area_code = c(203L, 203L),
    polity_code = c("ESP-1800-2025", NA_character_),
    value = c(10, 20)
  )
  orig_polity <- data.table::copy(dt$polity_code)
  out <- whep:::.prod_ensure_polity(dt, .copy = FALSE)
  expect_identical(dt$polity_code, orig_polity)
  expect_equal(out$polity_code, c("ESP-1800-2025", "ESP-1800-2025"))
})

test_that(".cb_extract_prod_rows filters production rows and .with_prod_extracts controls retention", {
  mk_cb <- function(src) {
    tibble::tribble(
      ~year, ~area,   ~area_code, ~item_cbs, ~item_cbs_code, ~element,     ~value,
      2010L, "Spain", 203L,       "Wheat",   2511L,          "production", 100,
      2010L, "Spain", 203L,       "Wheat",   2511L,          "food",       80
    )
  }
  prod_only <- whep:::.cb_extract_prod_rows(mk_cb("fbs_new"))
  expect_equal(nrow(prod_only), 1L)
  expect_equal(prod_only$element, "production")

  local_mocked_bindings(
    .extract_cb = function(pin_alias, years = NULL, elements = NULL, ...) {
      mk_cb(pin_alias)
    },
    .package = "whep"
  )

  with_ext <- suppressMessages(
    whep:::.with_prod_extracts(TRUE, whep:::.read_cbs_production(2010L))
  )
  without_ext <- suppressMessages(
    whep:::.with_prod_extracts(FALSE, whep:::.read_cbs_production(2010L))
  )
  expect_true(is.list(attr(with_ext, ".cb_extracts")))
  expect_null(attr(without_ext, ".cb_extracts"))
  with_ext_body <- tibble::as_tibble(with_ext)
  attr(with_ext_body, ".cb_extracts") <- NULL
  expect_equal(
    with_ext_body,
    tibble::as_tibble(without_ext)
  )
})

test_that(".int_yield_window_median matches reference on sparse, edge, and duplicate years", {
  set.seed(11L)
  dt <- data.table::data.table(
    polity_code = c(rep("ESP-1800-2025", 15L), rep("FRA-1800-2025", 4L)),
    item_prod_code = c(rep("15", 15L), rep("56", 4L)),
    year = c(
      c(1900L:1906L, 1909L, 1911L:1917L),
      c(1900L, 1901L, 1901L, 1905L)
    ),
    yield = c(
      c(
        1.1,
        2.5,
        0.9,
        100.0,
        1.3,
        NA_real_,
        1.7,
        2.1,
        1.4,
        1.8,
        1.2,
        1.9,
        1.6,
        1.5,
        2.0
      ),
      c(2.0, 4.0, 6.0, 8.0)
    )
  )
  ref_fn <- function(d) {
    vapply(
      seq_len(nrow(d)),
      function(i) {
        ok <- d$polity_code == d$polity_code[i] &
          d$item_prod_code == d$item_prod_code[i] &
          abs(d$year - d$year[i]) <= 5L
        stats::median(d$yield[ok])
      },
      numeric(1L)
    )
  }
  # Unique-year fast path (sorting network)
  esp_dt <- dt[polity_code == "ESP-1800-2025"]
  expect_identical(whep:::.int_yield_window_median(esp_dt), ref_fn(esp_dt))

  # Duplicate-year fallback path
  expect_identical(whep:::.int_yield_window_median(dt), ref_fn(dt))

  # Empty input
  expect_identical(whep:::.int_yield_window_median(dt[0L]), numeric(0L))
})

test_that("optimized build_production helpers keep caller data.table immutable and carry access", {
  dt <- data.table::data.table(
    year = c(2010L, 2010L),
    area = c("Spain", "Spain"),
    area_code = c(203L, 203L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_prod = c("Wheat", "Game meat"),
    item_prod_code = c("15", "1163"),
    item_cbs = c("Wheat and products", "Meat, Other"),
    item_cbs_code = c("2511", "2735"),
    live_anim = c(NA_character_, NA_character_),
    live_anim_code = c(NA_character_, NA_character_),
    unit = c("t", "t"),
    value = c(100, 10),
    source = c("FAOSTAT_prod", "FAOSTAT_prod")
  )
  attr(dt, "whep_access") <- "restricted"
  orig <- data.table::copy(dt)

  # .attach_area_label
  lbls <- data.table::data.table(
    polity_code = "ESP-1800-2025",
    year = 2010,
    area = "Spain"
  )
  out_lbl <- whep:::.attach_area_label(dt, lbls)
  expect_identical(dt, orig)
  expect_true(data.table::is.data.table(dt))
  expect_identical(attr(out_lbl, "whep_access"), "restricted")

  # .attach_production_flags (including all-NA year edge case)
  na_fl <- data.table::data.table(
    year = NA_integer_,
    polity_code = "ESP-1800-2025",
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat and products",
    item_cbs_code = "2511",
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    unit = "t",
    fao_flag_folded = "A"
  )
  expect_no_warning(out_fl_na <- whep:::.attach_production_flags(dt, na_fl))
  expect_identical(dt, orig)
  expect_true(data.table::is.data.table(dt))
  expect_identical(attr(out_fl_na, "whep_access"), "restricted")

  # .dedup_production (unique fast path & duplicate path)
  out_dd <- whep:::.dedup_production(dt)
  expect_identical(dt, orig)
  expect_true(data.table::is.data.table(dt))
  expect_s3_class(out_dd, "tbl_df")
  expect_null(attr(out_dd, ".internal.selfref"))
  expect_identical(attr(out_dd, "whep_access"), "restricted")

  # .add_game_meat
  out_gm <- whep:::.add_game_meat(dt)
  expect_identical(dt, orig)
  expect_true(data.table::is.data.table(dt))
  expect_equal(nrow(out_gm), 4L)
  expect_identical(attr(out_gm, "whep_access"), "restricted")
})

test_that(".label_completed_rows, .zero_proxy_land_areas, and .finalise_primary handle edge paths", {
  # Multi-label polity fallback in .label_completed_rows
  pre <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025", "ESP-1800-2025"),
    year = c(1950L, 1961L, 1962L),
    area = c(NA_character_, "Spain A", "Spain B")
  )
  out_multi <- whep:::.label_completed_rows(pre, "polity_code")
  expect_identical(out_multi$area[1L], "Spain A")

  # Single-label fast path
  pre_single <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    year = c(1950L, 1961L),
    area = c(NA_character_, "Spain")
  )
  out_single <- whep:::.label_completed_rows(pre_single, "polity_code")
  expect_identical(out_single$area, c("Spain", "Spain"))

  # .zero_proxy_land_areas with missing land_use column and empty rows
  no_lu <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    area = "Spain",
    year = 1950L,
    Cropland = 10,
    agriland = 0
  )
  expect_identical(
    whep:::.zero_proxy_land_areas(no_lu, "polity_code"),
    "Spain"
  )
  expect_identical(
    whep:::.zero_proxy_land_areas(no_lu[0L, ], "polity_code"),
    character()
  )

  # .finalise_primary carries access on both unique and duplicate key paths
  wide_u <- tibble::tibble(
    year = 2010L,
    area = "Spain",
    polity_code = "ESP-1800-2025",
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat and products",
    item_cbs_code = "2511",
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    source = "FAOSTAT_prod",
    ha = 10,
    LU = NA_real_,
    heads = NA_real_,
    tonnes = 30,
    t_ha = 3,
    t_LU = NA_real_,
    t_head = NA_real_
  )
  attr(wide_u, "whep_access") <- "restricted"
  fin_u <- suppressMessages(whep:::.finalise_primary(wide_u))
  expect_identical(attr(fin_u, "whep_access"), "restricted")

  wide_d <- dplyr::bind_rows(wide_u, wide_u)
  attr(wide_d, "whep_access") <- "restricted"
  fin_d <- suppressMessages(whep:::.finalise_primary(wide_d))
  expect_identical(attr(fin_d, "whep_access"), "restricted")
  expect_equal(nrow(fin_d), nrow(fin_u))
})

# -- Yield-chain scoping ceiling and mechanical guards (whep#1130) -------------

test_that("raw yield-chain inputs cannot be truncated: n > 40 stock count and full-span u_nest", {
  # Counterexample 1: `.combine_livestock()` branches on `fifelse(n > 40, NA, 0)`
  # over the full reporting span. A series reported for 41 years (1961-2001)
  # carries its stock into a missing 2010 row, whereas truncating raw inputs to
  # a 20-year window (2000-2020, n = 2 <= 40) collapses 2010 to 0.
  animals <- tibble::tribble(
    ~Item_Code, ~item_cbs_code, ~item_cbs, ~Livestock_name,
    1068,       1068,           "Ducks",   "Ducks"
  )
  yrs_obs <- 1961L:2001L
  fao_full <- dplyr::bind_rows(
    tibble::tibble(
      year = yrs_obs,
      polity_code = "ESP-1975-2025",
      item_prod_code = "1068",
      element = "Stocks",
      unit = "An",
      value = 500
    ),
    tibble::tibble(
      year = 2010L,
      polity_code = "FRA-1945-2025",
      item_prod_code = "1068",
      element = "Stocks",
      unit = "An",
      value = 800
    )
  )
  stocks_empty <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    item_cbs_code = numeric(0L),
    item_cbs = character(0L),
    value = numeric(0L)
  )
  full_liv <- whep:::.combine_livestock(fao_full, stocks_empty, animals)
  trunc_liv <- whep:::.combine_livestock(
    dplyr::filter(fao_full, .data$year >= 2000L),
    stocks_empty,
    animals
  )
  esp_2010_full <- dplyr::filter(
    full_liv,
    .data$polity_code == "ESP-1975-2025",
    .data$year == 2010L
  )$value
  esp_2010_trunc <- dplyr::filter(
    trunc_liv,
    .data$polity_code == "ESP-1975-2025",
    .data$year == 2010L
  )$value
  expect_equal(esp_2010_full, 500)
  expect_equal(esp_2010_trunc, 0)

  # Counterexample 2: Truncating raw inputs to 2000-2020 drops a 1975 duck-meat
  # report in FRA, removing FRA from `u_nest` at 2010 and changing `yield_glo`
  # for ESP in 2010. Full-span inputs + `.compute_yields(target_years = ...)`
  # stay bit-exact against full-range `.compute_yields()`.
  pr <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod,                       ~item_prod_code, ~unit,   ~value, ~source,        ~fao_flag,
    1975L, "FRA-1945-2025", "Ducks",                          "1068",          "LU",    10,     "FAOSTAT_prod", NA_character_,
    1975L, "FRA-1945-2025", "Meat of ducks, fresh or chilled","1069",          "t",     20,     "FAOSTAT_prod", "A",
    2010L, "FRA-1945-2025", "Ducks",                          "1068",          "LU",    10,     "FAOSTAT_prod", NA_character_,
    2010L, "DEU-1990-2025", "Ducks",                          "1068",          "LU",    10,     "FAOSTAT_prod", NA_character_,
    2010L, "DEU-1990-2025", "Meat of ducks, fresh or chilled","1069",          "t",     40,     "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Ducks",                          "1068",          "LU",    5,      "FAOSTAT_prod", NA_character_,
    2015L, "ESP-1975-2025", "Ducks",                          "1068",          "LU",    5,      "FAOSTAT_prod", NA_character_,
    2015L, "ESP-1975-2025", "Meat of ducks, fresh or chilled","1069",          "t",     NA_real_,"FAOSTAT_prod", NA_character_
  )
  empty_cbs <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    item_cbs_code = numeric(0L),
    item_cbs = character(0L),
    t_cbs = numeric(0L)
  )
  y_full <- suppressMessages(whep:::.compute_yields(pr, empty_cbs)) |>
    dplyr::filter(.data$year %in% 2007L:2013L)
  y_scoped <- suppressMessages(
    whep:::.compute_yields(pr, empty_cbs, target_years = 2007L:2013L)
  )
  y_trunc <- suppressMessages(
    whep:::.compute_yields(
      dplyr::filter(pr, .data$year >= 2000L),
      empty_cbs,
      target_years = 2007L:2013L
    )
  )
  expect_identical(y_scoped, y_full)
  # Full-span global yield at 2010 includes FRA (10 LU) + DEU (10 LU) +
  # ESP (5 LU) = 25 LU (40 / 25 = 1.6), whereas truncated inputs drop FRA
  # from `u_nest`, leaving DEU + ESP = 15 LU (40 / 15 = 8 / 3).
  deu_full_yg <- dplyr::filter(
    y_full,
    .data$year == 2010L,
    .data$polity_code == "DEU-1990-2025",
    .data$unit == "t_LU"
  )$yield_glo
  deu_trunc_yg <- dplyr::filter(
    y_trunc,
    .data$year == 2010L,
    .data$polity_code == "DEU-1990-2025",
    .data$unit == "t_LU"
  )$yield_glo
  expect_equal(deu_full_yg, 40 / 25)
  expect_equal(deu_trunc_yg, 40 / 15)
})

test_that(".compute_yields under ssm_local couples globally and matches unscoped", {
  pr <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod, ~item_prod_code, ~unit, ~value, ~source,        ~fao_flag,
    1980L, "ESP-1975-2025", "Wheat",    "15",            "ha",  100,    "FAOSTAT_prod", "A",
    1980L, "ESP-1975-2025", "Wheat",    "15",            "t",   200,    "FAOSTAT_prod", "A",
    1995L, "ESP-1975-2025", "Wheat",    "15",            "ha",  100,    "FAOSTAT_prod", "A",
    1995L, "ESP-1975-2025", "Wheat",    "15",            "t",   350,    "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Wheat",    "15",            "ha",  100,    "FAOSTAT_prod", "A",
    2020L, "ESP-1975-2025", "Wheat",    "15",            "ha",  100,    "FAOSTAT_prod", "A",
    2020L, "ESP-1975-2025", "Wheat",    "15",            "t",   500,    "FAOSTAT_prod", "A"
  )
  empty_cbs <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    item_cbs_code = numeric(0L),
    item_cbs = character(0L),
    t_cbs = numeric(0L)
  )
  unscoped <- suppressMessages(
    whep:::.compute_yields(pr, empty_cbs, gapfill_method = "ssm_local")
  )
  with_target <- suppressMessages(
    whep:::.compute_yields(
      pr,
      empty_cbs,
      gapfill_method = "ssm_local",
      target_years = 2007L:2013L
    )
  )
  expect_identical(with_target, unscoped)
})

test_that(".read_production disables extract retention on Stage 1b full-span CBS read", {
  seen <- new.env(parent = emptyenv())
  seen$extracts_flag <- list()
  testthat::local_mocked_bindings(
    .read_cbs_production = function(years = NULL, elements = NULL) {
      tag <- if (is.null(elements)) "stage1a" else "stage1b"
      seen$extracts_flag[[tag]] <- isTRUE(whep:::.prod_build_opts$extracts)
      out <- data.table::as.data.table(.stub_fao_rows(years))
      if (isTRUE(whep:::.prod_build_opts$extracts)) {
        attr(out, ".cb_extracts") <- list(tag = tag)
      }
      out
    },
    .read_fao_crop_liv = function(years = NULL) .stub_fao_rows(years),
    .build_fodder = function(fao_crop_liv, years = NULL, fodder_split = NULL) {
      fao_crop_liv[0, ]
    },
    .build_livestock_stocks = function(fao_combined, years = NULL) {
      fao_combined[0, ]
    },
    .build_livestock_slaughter = function(fao_combined) fao_combined[0, ],
    .combine_primary_raw = function(fao_combined, fao_liv_all) fao_combined,
    .compute_yields = function(primary_raw, cbs_prod_raw, target_years = NULL) {
      seen$cbs_has_extracts_attr <- !is.null(attr(cbs_prod_raw, ".cb_extracts"))
      primary_raw |>
        dplyr::select("year", "area_code") |>
        dplyr::left_join(.stub_yield_anchors(), by = "year") |>
        whep::fill_linear(yield_c, .by = "area_code")
    },
    .assemble_production_raw = function(yield_all, stocks = NULL, ...) {
      tibble::as_tibble(yield_all)
    },
    .prepare_historical_production = function(historical_data, years) {
      tibble::tibble()
    },
    .read_land_areas = function(years = NULL, ...) NULL,
    .read_int_yields = function(years = NULL) NULL,
    .historical_land_wide = function(land_method, years) NULL,
    .extend_historical = function(df, ...) df,
    .build_grassland = function(land_areas) tibble::tibble(),
    .production_flag_lookup = function(df) NULL,
    .add_historical_yields = function(df, int_yields) df,
    .finalise_primary = function(df) df,
    .attach_production_flags = function(df, flags) df,
    .package = "whep"
  )

  res <- suppressMessages(whep:::.read_production(2010L, 2010L))
  expect_true(seen$extracts_flag$stage1a)
  expect_false(seen$extracts_flag$stage1b)
  expect_false(seen$cbs_has_extracts_attr)
  expect_identical(attr(res, ".cb_extracts"), list(tag = "stage1a"))
})

test_that(".read_fodder_old pushes Fodder_green ItemCode filter and keeps exact rows", {
  seen <- new.env(parent = emptyenv())
  raw_fixture <- data.table::data.table(
    AreaCode = c(203L, 203L),
    ItemCode = c(636L, 15L),
    ItemName = c("Maize for forage+silage", "Wheat"),
    Year = c(2010L, 2010L),
    Value = c(1000, 5000)
  )
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      seen$pin <- pin_alias
      seen$spec <- whep:::.read_pushdown_env$spec
      data.table::copy(raw_fixture)
    },
    .package = "whep"
  )

  out <- whep:::.read_fodder_old(years = NULL)
  expect_identical(seen$pin, "faostat-production-old")
  expect_true(is.list(seen$spec$row_filter))
  pushed_codes <- seen$spec$row_filter[[1L]][["ItemCode"]]
  expect_true(636L %in% pushed_codes)
  expect_false(15L %in% pushed_codes)
  # Post-filter still drops non-fodder items even when a mock ignores pushdown.
  expect_equal(nrow(out), 1L)
  expect_identical(out$item_prod_code, "636")
  expect_identical(out$Cat_1, "Fodder_green")
})

test_that(".read_int_yields fast-paths post-1961 windows without reading pin", {
  seen <- new.env(parent = emptyenv())
  seen$called <- 0L
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      seen$called <- seen$called + 1L
      data.table::data.table(
        year = 1950,
        area_code = 203L,
        item_code = 15L,
        yield = 1.5
      )
    },
    .package = "whep"
  )

  post <- whep:::.read_int_yields(years = 2007L:2013L)
  expect_equal(seen$called, 0L)
  expect_equal(nrow(post), 0L)
  expect_identical(
    names(post),
    c(
      "year",
      "polity_code",
      "item_prod_code",
      "yield",
      "yield_spike_replaced",
      "area_code"
    )
  )
  expect_true(data.table::is.data.table(post))

  empty_yrs <- whep:::.read_int_yields(years = integer(0L))
  expect_equal(seen$called, 0L)
  expect_equal(nrow(empty_yrs), 0L)

  pre <- suppressMessages(whep:::.read_int_yields(years = 1950L:2010L))
  expect_equal(seen$called, 1L)
  expect_equal(nrow(pre), 1L)
})

# -- Offline invariant and edge-case hardening --------------------------------

test_that("production equals yield times area or herd across core pipeline stages", {
  pr <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod,                          ~item_prod_code, ~unit,   ~value, ~source,        ~fao_flag,
    2010L, "ESP-1975-2025", "Wheat",                             "15",            "ha",    200,    "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Wheat",                             "15",            "t",     640,    "FAOSTAT_prod", "A",
    2011L, "ESP-1975-2025", "Wheat",                             "15",            "ha",    250,    "FAOSTAT_prod", "A",
    2011L, "ESP-1975-2025", "Wheat",                             "15",            "t",     NA,     "FAOSTAT_prod", NA_character_,
    2010L, "ESP-1975-2025", "Ducks",                             "1068",          "LU",    10,     "FAOSTAT_prod", NA_character_,
    2010L, "ESP-1975-2025", "Ducks",                             "1068",          "heads", 1000,   "FAOSTAT_prod", NA_character_,
    2010L, "ESP-1975-2025", "Meat of ducks, fresh or chilled",   "1069",          "t",     25,     "FAOSTAT_prod", "A",
    2011L, "ESP-1975-2025", "Ducks",                             "1068",          "LU",    12,     "FAOSTAT_prod", NA_character_,
    2011L, "ESP-1975-2025", "Ducks",                             "1068",          "heads", 1200,   "FAOSTAT_prod", NA_character_,
    2011L, "ESP-1975-2025", "Meat of ducks, fresh or chilled",   "1069",          "t",     36,     "FAOSTAT_prod", "A"
  )
  empty_cbs <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    item_cbs_code = numeric(0L),
    item_cbs = character(0L),
    t_cbs = numeric(0L)
  )

  y_out <- suppressMessages(whep:::.compute_yields(pr, empty_cbs)) |>
    dplyr::mutate(area = "Spain")
  expect_true(all(y_out$t2 > 0))
  expect_true(all(y_out$fu2 > 0))
  expect_true(all(y_out$yield > 0))
  expect_equal(y_out$t2, y_out$fu2 * y_out$yield, tolerance = 1e-12)

  asm <- suppressMessages(whep:::.assemble_production_raw(y_out))
  expect_true(all(asm$value > 0))

  wheat_w <- asm |>
    dplyr::filter(.data$item_prod_code == "15") |>
    dplyr::select("year", "unit", "value") |>
    tidyr::pivot_wider(names_from = "unit", values_from = "value")
  expect_equal(wheat_w$tonnes, wheat_w$ha * wheat_w$t_ha, tolerance = 1e-12)
  expect_equal(wheat_w$tonnes[wheat_w$year == 2011L], 250 * (640 / 200))

  duck_w <- asm |>
    dplyr::filter(.data$item_prod_code == "1069") |>
    dplyr::select("year", "unit", "value") |>
    tidyr::pivot_wider(names_from = "unit", values_from = "value")
  duck_st <- asm |>
    dplyr::filter(.data$item_prod_code == "1068") |>
    dplyr::select("year", "unit", "value") |>
    tidyr::pivot_wider(names_from = "unit", values_from = "value")
  duck_all <- dplyr::left_join(duck_w, duck_st, by = "year")
  expect_equal(
    duck_all$tonnes,
    duck_all$heads * duck_all$t_head,
    tolerance = 1e-12
  )
  expect_equal(
    duck_all$tonnes,
    duck_all$LU * duck_all$t_LU,
    tolerance = 1e-12
  )

  # Tea (/ 4.37 for year > 1990) and paddy rice (* extraction rate) preserve
  # tonnes == ha * t_ha because both tonnes and t_ha scale while ha does not.
  tea_rice <- tibble::tribble(
    ~year, ~area,   ~area_code, ~polity_code,    ~item_prod,   ~item_prod_code, ~item_cbs,            ~item_cbs_code, ~live_anim,    ~live_anim_code, ~unit,    ~value, ~source,             ~fao_flag,
    1990L, "Spain", 203L,       "ESP-1975-2025", "Tea leaves", "667",           "Tea (including mate)", 2635L,        NA_character_, NA_character_,   "ha",     100,    "FAOSTAT_prod",      "A",
    1990L, "Spain", 203L,       "ESP-1975-2025", "Tea leaves", "667",           "Tea (including mate)", 2635L,        NA_character_, NA_character_,   "tonnes", 437,    "FAOSTAT_prod",      "A",
    1990L, "Spain", 203L,       "ESP-1975-2025", "Tea leaves", "667",           "Tea (including mate)", 2635L,        NA_character_, NA_character_,   "t_ha",   4.37,   "FAOSTAT_prod",      NA_character_,
    1991L, "Spain", 203L,       "ESP-1975-2025", "Tea leaves", "667",           "Tea (including mate)", 2635L,        NA_character_, NA_character_,   "ha",     100,    "FAOSTAT_prod",      "A",
    1991L, "Spain", 203L,       "ESP-1975-2025", "Tea leaves", "667",           "Tea (including mate)", 2635L,        NA_character_, NA_character_,   "tonnes", 437,    "FAOSTAT_prod",      "A",
    1991L, "Spain", 203L,       "ESP-1975-2025", "Tea leaves", "667",           "Tea (including mate)", 2635L,        NA_character_, NA_character_,   "t_ha",   4.37,   "FAOSTAT_prod",      NA_character_,
    2010L, "Spain", 203L,       "ESP-1975-2025", "Rice",       "27",            "Rice and products",  2807L,          NA_character_, NA_character_,   "ha",     50,     "FAOSTAT_prod",      "A",
    2010L, "Spain", 203L,       "ESP-1975-2025", "Rice",       "27",            "Rice and products",  2807L,          NA_character_, NA_character_,   "tonnes", 300,    "FAOSTAT_prod",      "A",
    2010L, "Spain", 203L,       "ESP-1975-2025", "Rice",       "27",            "Rice and products",  2807L,          NA_character_, NA_character_,   "t_ha",   6,      "FAOSTAT_prod",      NA_character_,
    2011L, "Spain", 203L,       "ESP-1975-2025", "Rice",       "27",            "Rice and products",  2807L,          NA_character_, NA_character_,   "tonnes", 200,    "imputed_cbs_ratio", NA_character_
  )
  fixed <- suppressMessages(whep:::.fix_production(tea_rice))
  rate <- whep:::.rice_milled_extraction_rate()

  tea_w <- fixed |>
    dplyr::filter(.data$item_prod == "Tea leaves") |>
    dplyr::select("year", "unit", "value") |>
    tidyr::pivot_wider(names_from = "unit", values_from = "value")
  expect_equal(tea_w$tonnes, tea_w$ha * tea_w$t_ha, tolerance = 1e-12)
  expect_equal(tea_w$tonnes[tea_w$year == 1990L], 437)
  expect_equal(tea_w$tonnes[tea_w$year == 1991L], 100)
  expect_equal(tea_w$ha, c(100, 100))

  rice_2010 <- fixed |>
    dplyr::filter(.data$item_prod_code == "27", .data$year == 2010L) |>
    dplyr::select("unit", "value") |>
    tidyr::pivot_wider(names_from = "unit", values_from = "value")
  expect_equal(rice_2010$ha, 50)
  expect_equal(rice_2010$tonnes, 300 * rate)
  expect_equal(rice_2010$t_ha, 6 * rate)
  expect_equal(
    rice_2010$tonnes,
    rice_2010$ha * rice_2010$t_ha,
    tolerance = 1e-12
  )
  expect_equal(
    fixed$value[fixed$item_prod_code == "27" & fixed$year == 2011L],
    200
  )
})

test_that("livestock unit conversions and slaughter share conservation hold", {
  # 1000 An -> * 1000 vs An -> * 1 exactness in .combine_livestock()
  an_sub <- whep::animals_codes |>
    dplyr::filter(.data$item_cbs_code %in% c(960, 961, 1068))
  fc_k <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element, ~unit,     ~value,
    2010L, "ESP-1975-2025", "1068",          "Stocks", "1000 An", 2.5,
    2010L, "ESP-1975-2025", "866",           "Stocks", "An",      1000
  )
  fc_an <- dplyr::mutate(
    fc_k,
    value = dplyr::if_else(
      .data$unit == "1000 An",
      .data$value * 1000,
      .data$value
    ),
    unit = "An"
  )
  st_sub <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_cbs,           ~value,
    2010L, "ESP-1975-2025", 960,            "Cattle, dairy",     300,
    2010L, "ESP-1975-2025", 961,            "Cattle, non-dairy", 700,
    2010L, "ESP-1975-2025", 1068,           "Ducks",             2500
  )
  comb_k <- whep:::.combine_livestock(fc_k, st_sub, an_sub)
  comb_an <- whep:::.combine_livestock(fc_an, st_sub, an_sub)
  expect_identical(comb_k, comb_an)
  expect_equal(
    comb_k$value[comb_k$item_cbs_code == 1068],
    2500
  )
  expect_equal(
    sum(comb_k$value[comb_k$item_cbs_code %in% c(960, 961)]),
    1000
  )

  # .finalise_livestock() exact LU == heads * LU_head and source mapping
  raw_liv <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_cbs,           ~value, ~source_value,
    2010L, "ESP-1975-2025", 960,            "Cattle, dairy",     300,    "Original",
    2010L, "ESP-1975-2025", 961,            "Cattle, non-dairy", 700,    "Linear interpolation",
    2010L, "ESP-1975-2025", 1068,           "Ducks",             2500,   "SSM_peer"
  )
  fin_liv <- whep:::.finalise_livestock(
    raw_liv,
    whep::animals_codes,
    whep::liv_lu_coefs
  )
  lu_ref <- whep::animals_codes |>
    dplyr::distinct(.data$item_cbs, .data$Animal_class) |>
    dplyr::left_join(whep::liv_lu_coefs, by = "Animal_class")
  fin_w <- fin_liv |>
    dplyr::select("item_prod", "unit", "value", "source") |>
    tidyr::pivot_wider(names_from = "unit", values_from = "value") |>
    dplyr::left_join(lu_ref, by = c("item_prod" = "item_cbs"))
  expect_equal(fin_w$LU, fin_w$heads * fin_w$LU_head, tolerance = 1e-12)
  expect_true(all(fin_w$LU >= 0 & fin_w$heads >= 0))
  expect_identical(
    fin_w$source[fin_w$item_prod == "Cattle, dairy"],
    "FAOSTAT_prod"
  )
  expect_identical(
    fin_w$source[fin_w$item_prod == "Cattle, non-dairy"],
    "fill_linear"
  )
  expect_identical(
    fin_w$source[fin_w$item_prod == "Ducks"],
    "SSM_peer_stock"
  )

  # .build_livestock_slaughter(): 1000 An scaling, non-split preservation, and
  # 100% conservation across split sub-items in observed + carried-forward years
  fc_sl <- tibble::tribble(
    ~year, ~area,   ~polity_code,    ~item_prod_code, ~element,                       ~unit,     ~value,
    2010L, "Spain", "ESP-1975-2025", "867",           "Producing Animals/Slaughtered", "1000 An", 4,
    2010L, "Spain", "ESP-1975-2025", "1069",          "Producing Animals/Slaughtered", "An",      750,
    2011L, "Spain", "ESP-1975-2025", "867",           "Producing Animals/Slaughtered", "1000 An", 5
  )
  sl_out <- suppressMessages(
    whep:::.build_livestock_slaughter(fc_sl, fao_stocks = st_sub)
  )
  expect_true(all(sl_out$unit == "slaughtered_heads"))
  expect_true(all(sl_out$value > 0))
  expect_equal(
    sl_out$value[sl_out$year == 2010L & sl_out$item_cbs_code == 1068],
    750
  )
  expect_equal(
    sum(sl_out$value[
      sl_out$year == 2010L & sl_out$item_cbs_code %in% c(960, 961)
    ]),
    4000
  )
  expect_equal(
    sum(sl_out$value[
      sl_out$year == 2011L & sl_out$item_cbs_code %in% c(960, 961)
    ]),
    5000
  )

  # .add_game_meat() exact factors: LU == 3 * t, heads == 0.3 * t, no fao_flag
  gm_in <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1975-2025",
    item_prod = "Game meat",
    item_prod_code = "1163",
    unit = "t",
    value = 40,
    source = "FAOSTAT_prod",
    fao_flag = "A"
  )
  gm_out <- whep:::.add_game_meat(gm_in)
  expect_equal(gm_out$value[gm_out$unit == "LU"], 120)
  expect_equal(gm_out$value[gm_out$unit == "heads"], 12)
  expect_true(all(gm_out$item_prod_code[gm_out$unit != "t"] == "1190"))
  expect_true(all(is.na(gm_out$fao_flag[gm_out$unit != "t"])))
})

test_that("fodder DM yield, EU AgriDB scaling, and area conservation hold", {
  # DM yield aggregation: exact yield_dm = dm * 4 / ha and ignores non-ha/t units
  wheat_bio <- whep::items_prod_full |>
    dplyr::filter(.data$item_prod_code == "15") |>
    dplyr::left_join(whep::biomass_coefs, by = "Name_biomass") |>
    dplyr::pull(.data$Product_kgDM_kgFM)
  fcl <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,   ~value,
    2010L, "ESP-1975-2025", "15",            "ha",    100,
    2010L, "ESP-1975-2025", "15",            "t",     300,
    2010L, "ESP-1975-2025", "866",           "heads", 9999,
    2011L, "ESP-1975-2025", "15",            "ha",    120,
    2011L, "ESP-1975-2025", "15",            "t",     360,
    2012L, "ESP-1975-2025", "15",            "ha",    120,
    2012L, "ESP-1975-2025", "15",            "t",     360,
    2013L, "ESP-1975-2025", "15",            "ha",    120,
    2013L, "ESP-1975-2025", "15",            "t",     360
  )
  dm_y <- whep:::.compute_dm_yield(
    fcl,
    whep::items_prod_full,
    whep::biomass_coefs
  )
  expect_equal(dm_y$dm[dm_y$year == 2010L], 300 * wheat_bio, tolerance = 1e-12)
  expect_equal(
    dm_y$yield_dm,
    dm_y$dm * 4 / dm_y$ha,
    tolerance = 1e-12
  )

  # EU AgriDB Mha -> ha (* 1e6) and 100% area conservation across items sharing
  # "Other root crops n.e.c." under both fodder_split = "fao_mix" and "equal".
  i_fod <- tibble::tribble(
    ~year, ~polity_code,    ~area,   ~item_prod,          ~item_prod_code, ~element,     ~unit, ~value,
    2010L, "ESP-1975-2025", "Spain", "Turnips for fodder", "646",          "production", "t",   300,
    2010L, "ESP-1975-2025", "Spain", "Beets for fodder",   "647",          "production", "t",   900,
    2013L, "ESP-1975-2025", "Spain", "Turnips for fodder", "646",          "production", "t",   999999
  )
  eu_fod <- tibble::tribble(
    ~year, ~polity_code,    ~area,   ~Name_Eurostat,          ~Label, ~Unit, ~value,
    2010L, "ESP-1975-2025", "Spain", "Other root crops n.e.c.", "Area", "Mha", 0.002
  )
  for (split_mode in c("fao_mix", "equal")) {
    out_f <- whep:::.combine_fodder(
      i_fod,
      eu_fod,
      dm_y,
      whep::items_prod_full,
      whep::biomass_coefs,
      fodder_split = split_mode
    )
    ha_2010 <- out_f |>
      dplyr::filter(.data$year == 2010L, .data$unit == "ha") |>
      dplyr::pull(.data$value)
    expect_equal(sum(ha_2010), 2000, tolerance = 1e-9)
    expect_true(all(out_f$value > 0))
    # Year 2013 bad FAO row (999999 t) must be excluded.
    expect_false(any(out_f$year == 2013L))
  }

  # .build_fodder() offline end-to-end with mocked readers trims to `years`
  # and satisfies exact t = ha * yield_dm / Product_kgDM_kgFM.
  testthat::local_mocked_bindings(
    .read_fodder_old = function(years = NULL) {
      tibble::tribble(
        ~year, ~polity_code,    ~area,   ~item_prod,                 ~item_prod_code, ~element,     ~unit, ~value,
        2010L, "ESP-1975-2025", "Spain", "Forage and silage, maize", "636",           "production", "t",   1000,
        2011L, "ESP-1975-2025", "Spain", "Forage and silage, maize", "636",           "production", "t",   1200,
        2013L, "ESP-1975-2025", "Spain", "Forage and silage, maize", "636",           "production", "t",   999999
      )
    },
    .read_fodder_euadb = function(years = NULL) {
      tibble::tibble(
        year = integer(0L),
        polity_code = character(0L),
        area = character(0L),
        area_code = integer(0L),
        Name_Eurostat = character(0L),
        Label = character(0L),
        Unit = character(0L),
        value = numeric(0L)
      )
    },
    .package = "whep"
  )
  bf_out <- suppressMessages(whep:::.build_fodder(fcl, years = 2010L:2011L))
  expect_setequal(unique(bf_out$year), c(2010L, 2011L))
  bf_w <- bf_out |>
    dplyr::select("year", "unit", "value") |>
    tidyr::pivot_wider(names_from = "unit", values_from = "value") |>
    dplyr::left_join(dplyr::select(dm_y, "year", "yield_dm"), by = "year")
  maize_bio <- whep::items_prod_full |>
    dplyr::filter(.data$item_prod_code == "636") |>
    dplyr::left_join(whep::biomass_coefs, by = "Name_biomass") |>
    dplyr::pull(.data$Product_kgDM_kgFM)
  expect_equal(
    bf_w$t,
    bf_w$ha * bf_w$yield_dm / maize_bio,
    tolerance = 1e-10
  )
})

test_that("land wide aggregation, grassland conversion, and collapse repair invariants hold", {
  land <- tibble::tribble(
    ~year, ~area,   ~polity_code,    ~Land_Use, ~Area_Mha,
    2010L, "Spain", "ESP-1975-2025", "c3ann",   1.5,
    2010L, "Spain", "ESP-1975-2025", "c3per",   0.5,
    2010L, "Spain", "ESP-1975-2025", "c4ann",   0.25,
    2010L, "Spain", "ESP-1975-2025", "c4per",   0.1,
    2010L, "Spain", "ESP-1975-2025", "c3nfx",   0.15,
    2010L, "Spain", "ESP-1975-2025", "pastr",   2.0,
    2010L, "Spain", "ESP-1975-2025", "range",   3.5,
    2010L, "Spain", "ESP-1975-2025", "primf",   9.0,
    2010L, "Spain", "ESP-1975-2025", "urban",   1.0,
    2011L, "Spain", "ESP-1975-2025", "pastr",   2.2,
    2011L, "Spain", "ESP-1975-2025", "range",   3.3
  )
  lw <- whep:::.land_wide_from_areas(land, area_key = "polity_code")
  expect_equal(lw$Cropland[lw$year == 2010L], 2.5)
  expect_equal(lw$Pasture[lw$year == 2010L], 5.5)
  expect_equal(lw$agriland, lw$Cropland + lw$Pasture, tolerance = 1e-12)

  # Missing Cropland or missing Pasture zero-fills cleanly.
  lw_crop_only <- whep:::.land_wide_from_areas(
    dplyr::filter(land, .data$Land_Use == "c3ann"),
    area_key = "polity_code"
  )
  expect_equal(lw_crop_only$Pasture, 0)
  expect_equal(lw_crop_only$agriland, lw_crop_only$Cropland)

  lw_past_only <- whep:::.land_wide_from_areas(
    dplyr::filter(land, .data$Land_Use == "pastr"),
    area_key = "polity_code"
  )
  expect_true(all(lw_past_only$Cropland == 0))
  expect_equal(lw_past_only$agriland, lw_past_only$Pasture)

  # .build_grassland(): exact Mha * 1e6, codes 3001/3002/3000, held_years tagging
  attr(land, "held_years") <- 2011L
  gr <- suppressMessages(whep:::.build_grassland(land))
  expect_true(all(gr$unit == "ha"))
  expect_true(all(gr$item_cbs_code == 3000L))
  expect_equal(
    gr$value[gr$year == 2010L & gr$item_prod_code == "3001"],
    2.0e6
  )
  expect_equal(
    gr$value[gr$year == 2010L & gr$item_prod_code == "3002"],
    3.5e6
  )
  expect_true(all(gr$source[gr$year == 2010L] == "LUH2_grassland"))
  expect_true(all(gr$source[gr$year == 2011L] == "LUH2_grassland_held"))

  # Cropland-only input returns empty grassland tibble with valid schema.
  gr_empty <- suppressMessages(
    whep:::.build_grassland(dplyr::filter(land, .data$Land_Use == "c3ann"))
  )
  expect_equal(nrow(gr_empty), 0L)
  expect_true(all(
    c("year", "polity_code", "item_prod_code", "value", "unit") %in%
      names(gr_empty)
  ))

  # .fix_luh2_crop_collapse(): repairs isolated dip to exact adjacent mean and
  # leaves healthy series and non-crop rows untouched.
  col_df <- tibble::tribble(
    ~year, ~area,   ~polity_code,    ~Land_Use, ~Area_Mha,
    1950L, "Spain", "ESP-1939-1975", "c3ann",   8.0,
    1950L, "Spain", "ESP-1939-1975", "pastr",   5.0,
    1951L, "Spain", "ESP-1939-1975", "c3ann",   0.01,
    1951L, "Spain", "ESP-1939-1975", "pastr",   0.01,
    1952L, "Spain", "ESP-1939-1975", "c3ann",   12.0,
    1952L, "Spain", "ESP-1939-1975", "pastr",   5.0
  )
  repaired <- suppressMessages(whep:::.fix_luh2_crop_collapse(col_df))
  expect_equal(
    repaired$Area_Mha[repaired$year == 1951L & repaired$Land_Use == "c3ann"],
    10.0
  )
  expect_equal(
    repaired$Area_Mha[repaired$year == 1951L & repaired$Land_Use == "pastr"],
    0.01
  )
  healthy <- dplyr::mutate(
    col_df,
    Area_Mha = ifelse(.data$year == 1951L, 9.0, .data$Area_Mha)
  )
  expect_identical(whep:::.fix_luh2_crop_collapse(healthy), healthy)
})

test_that("pre-1961 and post-1961 splicing conserves anchors, ratios, and bridge spans", {
  # .historical_bridge_years(), .yield_chain_years(), .trim_yield_chain()
  expect_identical(whep:::.historical_bridge_years(integer(0L)), integer(0L))
  expect_identical(whep:::.historical_bridge_years(2010L:2012L), 2010L:2012L)
  expect_identical(
    whep:::.historical_bridge_years(c(1958L, 2010L)),
    c(1958L, 1959L, 1960L, 1961L, 2010L)
  )
  expect_identical(whep:::.yield_chain_years(1990L, 2010L), 1850L:2023L)
  expect_identical(whep:::.yield_chain_years(1840L, 2030L), 1840L:2030L)

  tb_y <- tibble::tibble(year = 2008L:2012L, value = seq_len(5L))
  dt_y <- data.table::as.data.table(tb_y)
  expect_s3_class(
    whep:::.trim_yield_chain(tb_y, 2008L:2012L, 2010L:2011L),
    "tbl_df"
  )
  expect_true(
    data.table::is.data.table(
      whep:::.trim_yield_chain(dt_y, 2008L:2012L, 2010L:2011L)
    )
  )

  # .extend_historical() under "legacy": exact proxy ratios pre-1962, post-1961
  # rows untouched verbatim, livestock yields flat, historical anchor preserved.
  pr2 <- tibble::tribble(
    ~year, ~area,   ~polity_code,    ~item_prod, ~item_prod_code, ~item_cbs,           ~item_cbs_code, ~live_anim,    ~live_anim_code, ~unit,    ~value, ~source,
    1961L, "Spain", "ESP-1939-1975", "Wheat",    "15",            "Wheat and products", 2511L,         NA_character_, NA_character_,   "ha",     100,    "FAOSTAT_prod",
    1961L, "Spain", "ESP-1939-1975", "Wheat",    "15",            "Wheat and products", 2511L,         NA_character_, NA_character_,   "tonnes", 200,    "FAOSTAT_prod",
    1962L, "Spain", "ESP-1939-1975", "Wheat",    "15",            "Wheat and products", 2511L,         NA_character_, NA_character_,   "ha",     130,    "FAOSTAT_prod",
    1962L, "Spain", "ESP-1939-1975", "Wheat",    "15",            "Wheat and products", 2511L,         NA_character_, NA_character_,   "tonnes", 299,    "FAOSTAT_prod",
    1961L, "Spain", "ESP-1939-1975", "Cattle",   "960",           "Cattle, dairy",      960L,          NA_character_, NA_character_,   "heads",  500,    "FAOSTAT_prod",
    1961L, "Spain", "ESP-1939-1975", "Milk",     "882",           "Milk",               2848L,         "Cattle",      "960",           "t_head", 2.5,    "FAOSTAT_prod"
  )
  la <- tibble::tribble(
    ~year, ~area,   ~polity_code,    ~Land_Use, ~Area_Mha,
    1959L, "Spain", "ESP-1939-1975", "c3ann",   5,
    1959L, "Spain", "ESP-1939-1975", "pastr",   5,
    1960L, "Spain", "ESP-1939-1975", "c3ann",   8,
    1960L, "Spain", "ESP-1939-1975", "pastr",   7,
    1961L, "Spain", "ESP-1939-1975", "c3ann",   10,
    1961L, "Spain", "ESP-1939-1975", "pastr",   10
  )
  ext <- suppressMessages(
    whep:::.extend_historical(
      pr2,
      tibble::tibble(year = 1959L:1962L),
      la,
      backcast_method = "legacy"
    )
  )
  # Cropland ratio: 1960 = 100 * (8 / 10) = 80, 1959 = 100 * (5 / 10) = 50
  expect_equal(
    ext$value[
      ext$year == 1960L & ext$item_prod_code == "15" & ext$unit == "ha"
    ],
    80,
    tolerance = 1e-12
  )
  expect_equal(
    ext$value[
      ext$year == 1959L & ext$item_prod_code == "15" & ext$unit == "ha"
    ],
    50,
    tolerance = 1e-12
  )
  # Agriland ratio: 1960 = 500 * (15 / 20) = 375, 1959 = 500 * (10 / 20) = 250
  expect_equal(
    ext$value[
      ext$year == 1960L & ext$item_prod_code == "960" & ext$unit == "heads"
    ],
    375,
    tolerance = 1e-12
  )
  expect_equal(
    ext$value[
      ext$year == 1959L & ext$item_prod_code == "960" & ext$unit == "heads"
    ],
    250,
    tolerance = 1e-12
  )
  # Livestock yield stays flat pre-1961 with fill_linear_historical
  milk_pre <- dplyr::filter(
    ext,
    .data$item_prod_code == "882",
    .data$year < 1961L
  )
  expect_equal(milk_pre$value, c(2.5, 2.5))
  expect_true(all(milk_pre$source == "fill_linear_historical"))
  # Post-1961 values untouched
  expect_equal(
    ext$value[
      ext$year == 1962L & ext$item_prod_code == "15" & ext$unit == "tonnes"
    ],
    299
  )

  # .add_historical_yields() enforces tonnes == ha * t_ha across 1959-1962
  iy <- data.table::data.table(
    year = c(1959, 1960, 1961),
    polity_code = rep("ESP-1939-1975", 3L),
    item_prod_code = rep("15", 3L),
    yield = c(1.0, 1.5, 2.0),
    yield_spike_replaced = c(FALSE, FALSE, FALSE)
  )
  wide_y <- suppressMessages(whep:::.add_historical_yields(ext, iy))
  w_wheat <- wide_y[wide_y$item_prod_code == "15", ]
  expect_equal(w_wheat$tonnes, w_wheat$ha * w_wheat$t_ha, tolerance = 1e-12)
  expect_equal(w_wheat$t_ha[w_wheat$year == 1960L], 1.5, tolerance = 1e-12)
  expect_equal(w_wheat$t_ha[w_wheat$year == 1959L], 1.0, tolerance = 1e-12)
  expect_equal(w_wheat$tonnes[w_wheat$year == 1962L], 299)
})

test_that("scoped .compute_yields matches unscoped across crops, doubles, livestock, and CBS", {
  pr <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod,                        ~item_prod_code, ~unit,   ~value, ~source,        ~fao_flag,
    2005L, "ESP-1975-2025", "Wheat",                           "15",            "ha",    100,    "FAOSTAT_prod", "A",
    2005L, "ESP-1975-2025", "Wheat",                           "15",            "t",     200,    "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Wheat",                           "15",            "ha",    NA,     "FAOSTAT_prod", NA_character_,
    2010L, "ESP-1975-2025", "Wheat",                           "15",            "t",     NA,     "FAOSTAT_prod", NA_character_,
    2015L, "ESP-1975-2025", "Wheat",                           "15",            "ha",    100,    "FAOSTAT_prod", "A",
    2015L, "ESP-1975-2025", "Wheat",                           "15",            "t",     400,    "FAOSTAT_prod", "A",
    2005L, "ESP-1975-2025", "Linseed",                         "333",           "ha",    50,     "FAOSTAT_prod", "A",
    2005L, "ESP-1975-2025", "Linseed",                         "333",           "t",     100,    "FAOSTAT_prod", "A",
    2005L, "ESP-1975-2025", "Flax, raw or retted",             "771",           "ha",    50,     "FAOSTAT_prod", "A",
    2005L, "ESP-1975-2025", "Flax, raw or retted",             "771",           "t",     25,     "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Linseed",                         "333",           "ha",    60,     "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Linseed",                         "333",           "t",     120,    "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Flax, raw or retted",             "771",           "ha",    60,     "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Flax, raw or retted",             "771",           "t",     30,     "FAOSTAT_prod", "A",
    2005L, "FRA-1945-2025", "Ducks",                           "1068",          "LU",    20,     "FAOSTAT_prod", NA_character_,
    2005L, "FRA-1945-2025", "Meat of ducks, fresh or chilled", "1069",          "t",     40,     "FAOSTAT_prod", "A",
    2010L, "FRA-1945-2025", "Ducks",                           "1068",          "LU",    25,     "FAOSTAT_prod", NA_character_,
    2015L, "FRA-1945-2025", "Ducks",                           "1068",          "LU",    30,     "FAOSTAT_prod", NA_character_,
    2015L, "FRA-1945-2025", "Meat of ducks, fresh or chilled", "1069",          "t",     90,     "FAOSTAT_prod", "A"
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_cbs,            ~t_cbs,
    2005L, "ESP-1975-2025", 2511,           "Wheat and products", 400,
    2010L, "ESP-1975-2025", 2511,           "Wheat and products", 500,
    2015L, "ESP-1975-2025", 2511,           "Wheat and products", 800
  )

  y_full <- suppressMessages(whep:::.compute_yields(pr, cbs)) |>
    dplyr::filter(.data$year %in% 2009L:2011L)
  y_scoped <- suppressMessages(
    whep:::.compute_yields(pr, cbs, target_years = 2009L:2011L)
  )
  expect_identical(y_scoped, y_full)

  # Off-window CBS anchor (ratio 0.5) imputes Wheat 2010 as 500 * 0.5 = 250 t
  w2010 <- dplyr::filter(
    y_scoped,
    .data$year == 2010L,
    .data$item_prod_code == "15"
  )
  expect_equal(w2010$t2, 250, tolerance = 1e-12)
  expect_equal(w2010$source, "imputed_cbs_ratio")
  expect_equal(w2010$fu2, 250 / 3, tolerance = 1e-12)

  # Non-overlapping target_years returns 0 rows cleanly.
  y_none <- suppressMessages(
    whep:::.compute_yields(pr, cbs, target_years = 2020L:2022L)
  )
  expect_equal(nrow(y_none), 0L)
})

test_that("source rank order, idempotency, and dissolved-country boundaries hold", {
  ordered_srcs <- c(
    "FAOSTAT_prod",
    "EuropeAgriDB",
    "historical_mitchell",
    "imputed_yield",
    "imputed_cbs_ratio",
    "DM_yield_estimate_carried_forward",
    "fill_linear",
    "fill_linear_historical",
    "LUH2_cropland",
    "LUH2_agriland",
    "LUH2_grassland",
    "Estimated",
    "some_unlisted_source"
  )
  ranks <- whep:::.prod_source_rank(ordered_srcs)
  expect_identical(ranks, seq_along(ordered_srcs))
  expect_identical(
    whep:::.prod_source_rank(paste0(ordered_srcs, ":yield_spike_replaced")),
    ranks
  )
  expect_identical(whep:::.prod_source_rank(character(0L)), integer(0L))
  expect_identical(whep:::.prod_source_rank(NA_character_), 13L)
  expect_identical(
    whep:::.prod_source_rank(c(
      "SSM_peer_stock",
      "SSM_proxy_stock",
      "SSM_local_stock"
    )),
    c(7L, 7L, 7L)
  )
  expect_identical(
    whep:::.prod_source_rank(c(
      "LUH2_SSM_cropland",
      "LUH2_polity_SSM_cropland"
    )),
    c(9L, 9L)
  )
  expect_identical(
    whep:::.prod_source_rank(c(
      "LUH2_SSM_agriland",
      "LUH2_polity_SSM_agriland",
      "SSM_pop"
    )),
    c(10L, 10L, 10L)
  )

  # Idempotency of .dedup_production(), .round_reproducible(),
  # .strip_int_yield_spike_tag(), and .prod_ensure_polity()
  dd_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value, ~source,
    2010L, "ESP-1975-2025", "15",            "tonnes", 200,    "Estimated",
    2010L, "ESP-1975-2025", "15",            "tonnes", 300,    "FAOSTAT_prod",
    2010L, "ESP-1975-2025", "27",            "tonnes", 50,     "LUH2_cropland"
  )
  dd1 <- whep:::.dedup_production(dd_in)
  dd2 <- whep:::.dedup_production(dd1)
  expect_identical(dd2, dd1)
  expect_equal(dd1$value[dd1$item_prod_code == "15"], 300)

  nums <- c(0, -0, 1.234567891234, -987654321.123, NA_real_, NaN, Inf, -Inf)
  r1 <- whep:::.round_reproducible(nums)
  r2 <- whep:::.round_reproducible(r1)
  expect_identical(r2, r1)
  expect_identical(whep:::.round_reproducible(numeric(0L)), numeric(0L))

  tags <- c(
    "LUH2_cropland:yield_spike_replaced",
    "FAOSTAT_prod",
    NA_character_
  )
  s1 <- whep:::.strip_int_yield_spike_tag(tags)
  expect_identical(whep:::.strip_int_yield_spike_tag(s1), s1)
  expect_identical(s1, c("LUH2_cropland", "FAOSTAT_prod", NA_character_))
  expect_identical(
    whep:::.strip_int_yield_spike_tag(character(0L)),
    character(0L)
  )

  ep_in <- tibble::tibble(year = 2010L, area_code = 203L, value = 10)
  ep1 <- whep:::.prod_ensure_polity(ep_in)
  expect_identical(whep:::.prod_ensure_polity(ep1), ep1)

  # Exhaustive exact boundary years + idempotency for .filter_dissolved_countries()
  diss <- tibble::tribble(
    ~polity_code,    ~year, ~expect_keep,
    "F51-1947-1993", 1992L, TRUE,
    "F51-1947-1993", 1993L, FALSE,
    "CZE-1993-2025", 1992L, FALSE,
    "CZE-1993-2025", 1993L, TRUE,
    "SVK-1993-2025", 1992L, FALSE,
    "SVK-1993-2025", 1993L, TRUE,
    "LTU-1991-2025", 1991L, FALSE,
    "LTU-1991-2025", 1992L, TRUE,
    "LVA-1991-2025", 1991L, FALSE,
    "LVA-1991-2025", 1992L, TRUE,
    "EST-1991-2025", 1991L, FALSE,
    "EST-1991-2025", 1992L, TRUE,
    "SVN-1992-2025", 1991L, FALSE,
    "SVN-1992-2025", 1992L, TRUE,
    "HRV-1992-2025", 1991L, FALSE,
    "HRV-1992-2025", 1992L, TRUE,
    "BLX-1850-1999", 1999L, TRUE,
    "BLX-1850-1999", 2000L, FALSE,
    "BEL-1831-2025", 1999L, FALSE,
    "BEL-1831-2025", 2000L, TRUE,
    "LUX-1839-2025", 1999L, FALSE,
    "LUX-1839-2025", 2000L, TRUE,
    "ESP-1975-2025", 1991L, TRUE
  )
  f1 <- suppressMessages(whep:::.filter_dissolved_countries(diss))
  f2 <- suppressMessages(whep:::.filter_dissolved_countries(f1))
  expect_identical(f2, f1)
  expect_identical(f1, dplyr::filter(diss, .data$expect_keep))
})

test_that("row-order invariance holds across aggregation and reconciliation helpers", {
  canon <- function(df, cols) {
    dplyr::arrange(tibble::as_tibble(df), dplyr::across(dplyr::all_of(cols)))
  }

  # DM yield aggregation
  fcl <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit, ~value,
    2010L, "ESP-1975-2025", "15",            "ha",  100,
    2010L, "ESP-1975-2025", "15",            "t",   300,
    2011L, "ESP-1975-2025", "15",            "ha",  120,
    2011L, "ESP-1975-2025", "15",            "t",   390,
    2010L, "FRA-1945-2025", "15",            "ha",  200,
    2010L, "FRA-1945-2025", "15",            "t",   700
  )
  rev_fcl <- fcl[rev(seq_len(nrow(fcl))), ]
  dm_a <- whep:::.compute_dm_yield(
    fcl,
    whep::items_prod_full,
    whep::biomass_coefs
  )
  dm_b <- whep:::.compute_dm_yield(
    rev_fcl,
    whep::items_prod_full,
    whep::biomass_coefs
  )
  expect_equal(
    canon(dm_a, c("year", "polity_code")),
    canon(dm_b, c("year", "polity_code"))
  )

  # Fodder combination
  i_fod <- tibble::tribble(
    ~year, ~polity_code,    ~area,    ~item_prod,                 ~item_prod_code, ~element,     ~unit, ~value,
    2010L, "ESP-1975-2025", "Spain",  "Forage and silage, maize", "636",           "production", "t",   1000,
    2011L, "ESP-1975-2025", "Spain",  "Forage and silage, maize", "636",           "production", "t",   1200,
    2010L, "FRA-1945-2025", "France", "Forage and silage, maize", "636",           "production", "t",   2000
  )
  eu_empty <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    area = character(0L),
    Name_Eurostat = character(0L),
    Label = character(0L),
    Unit = character(0L),
    value = numeric(0L)
  )
  cf_a <- whep:::.combine_fodder(
    i_fod,
    eu_empty,
    dm_a,
    whep::items_prod_full,
    whep::biomass_coefs
  )
  cf_b <- whep:::.combine_fodder(
    i_fod[rev(seq_len(nrow(i_fod))), ],
    eu_empty,
    dm_b,
    whep::items_prod_full,
    whep::biomass_coefs
  )
  fod_keys <- c("year", "polity_code", "item_prod_code", "unit")
  expect_equal(canon(cf_a, fod_keys), canon(cf_b, fod_keys))

  # Livestock stock-share splitting and combination
  an_sub <- whep::animals_codes |>
    dplyr::filter(.data$item_cbs_code %in% c(960, 961))
  fc_l <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~element, ~unit, ~value,
    2010L, "ESP-1975-2025", "866",           "Stocks", "An",  1000,
    2011L, "ESP-1975-2025", "866",           "Stocks", "An",  1200,
    2010L, "FRA-1945-2025", "866",           "Stocks", "An",  2000
  )
  st_l <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_cbs,           ~value,
    2010L, "ESP-1975-2025", 960,            "Cattle, dairy",     300,
    2010L, "ESP-1975-2025", 961,            "Cattle, non-dairy", 700,
    2010L, "FRA-1945-2025", 960,            "Cattle, dairy",     800,
    2010L, "FRA-1945-2025", 961,            "Cattle, non-dairy", 1200
  )
  cl_a <- whep:::.combine_livestock(fc_l, st_l, an_sub)
  cl_b <- whep:::.combine_livestock(
    fc_l[rev(seq_len(nrow(fc_l))), ],
    st_l[rev(seq_len(nrow(st_l))), ],
    an_sub
  )
  liv_keys <- c("year", "polity_code", "item_cbs_code")
  expect_equal(canon(cl_a, liv_keys), canon(cl_b, liv_keys))

  # Primary combination and yield calculation
  pr_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod, ~item_prod_code, ~unit, ~value, ~source,        ~fao_flag,
    2010L, "ESP-1975-2025", "Wheat",    "15",            "ha",  100,    "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Wheat",    "15",            "t",   300,    "FAOSTAT_prod", "A",
    2011L, "ESP-1975-2025", "Wheat",    "15",            "ha",  110,    "FAOSTAT_prod", "A",
    2010L, "FRA-1945-2025", "Wheat",    "15",            "ha",  200,    "FAOSTAT_prod", "A",
    2010L, "FRA-1945-2025", "Wheat",    "15",            "t",   700,    "FAOSTAT_prod", "A"
  )
  empty_cbs <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    item_cbs_code = numeric(0L),
    item_cbs = character(0L),
    t_cbs = numeric(0L)
  )
  cpr_a <- suppressMessages(whep:::.combine_primary_raw(pr_in, pr_in[0L, ]))
  cpr_b <- suppressMessages(
    whep:::.combine_primary_raw(pr_in[rev(seq_len(nrow(pr_in))), ], pr_in[0L, ])
  )
  cpr_keys <- c("year", "polity_code", "item_prod_code", "unit")
  expect_equal(canon(cpr_a, cpr_keys), canon(cpr_b, cpr_keys))

  cy_a <- suppressMessages(whep:::.compute_yields(cpr_a, empty_cbs))
  cy_b <- suppressMessages(whep:::.compute_yields(cpr_b, empty_cbs))
  expect_equal(canon(cy_a, cpr_keys), canon(cy_b, cpr_keys))

  # Land wide aggregation and grassland build
  land <- tibble::tribble(
    ~year, ~area,    ~polity_code,    ~Land_Use, ~Area_Mha,
    2010L, "Spain",  "ESP-1975-2025", "c3ann",   2.0,
    2010L, "Spain",  "ESP-1975-2025", "pastr",   1.5,
    2010L, "Spain",  "ESP-1975-2025", "range",   3.0,
    2010L, "France", "FRA-1945-2025", "c3ann",   4.0,
    2010L, "France", "FRA-1945-2025", "pastr",   2.5
  )
  rev_land <- land[rev(seq_len(nrow(land))), ]
  expect_equal(
    canon(whep:::.land_wide_from_areas(land), c("year", "polity_code")),
    canon(whep:::.land_wide_from_areas(rev_land), c("year", "polity_code"))
  )
  expect_equal(
    canon(
      suppressMessages(whep:::.build_grassland(land)),
      c("year", "polity_code", "item_prod_code")
    ),
    canon(
      suppressMessages(whep:::.build_grassland(rev_land)),
      c("year", "polity_code", "item_prod_code")
    )
  )

  # .dedup_production() with strictly ranked competing sources
  dd <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value, ~source,
    2010L, "ESP-1975-2025", "15",            "tonnes", 100,    "Estimated",
    2010L, "ESP-1975-2025", "15",            "tonnes", 300,    "FAOSTAT_prod",
    2010L, "FRA-1945-2025", "15",            "tonnes", 200,    "LUH2_cropland",
    2010L, "FRA-1945-2025", "15",            "tonnes", 250,    "imputed_yield"
  )
  expect_equal(
    canon(whep:::.dedup_production(dd), cpr_keys),
    canon(whep:::.dedup_production(dd[rev(seq_len(nrow(dd))), ]), cpr_keys)
  )

  # International yield window median and flag folding lookup
  iy_dt <- data.table::data.table(
    polity_code = rep("ESP-1939-1975", 5L),
    item_prod_code = rep("15", 5L),
    year = c(1950L, 1951L, 1952L, 1953L, 1954L),
    yield = c(1.0, 1.2, 20.0, 1.1, 1.3)
  )
  ord_rev <- rev(seq_len(nrow(iy_dt)))
  med_fwd <- whep:::.int_yield_window_median(iy_dt)
  med_rev <- whep:::.int_yield_window_median(iy_dt[ord_rev])
  expect_equal(rev(med_rev), med_fwd)

  fl_in <- tibble::tribble(
    ~year, ~area,   ~polity_code,    ~item_prod, ~item_prod_code, ~item_cbs,           ~item_cbs_code, ~live_anim,    ~live_anim_code, ~unit,    ~fao_flag,
    2010L, "Spain", "ESP-1975-2025", "Wheat",    "15",            "Wheat and products", 2511L,         NA_character_, NA_character_,   "tonnes", "A",
    2010L, "Spain", "ESP-1975-2025", "Wheat",    "15",            "Wheat and products", 2511L,         NA_character_, NA_character_,   "tonnes", "A",
    2011L, "Spain", "ESP-1975-2025", "Wheat",    "15",            "Wheat and products", 2511L,         NA_character_, NA_character_,   "tonnes", "A",
    2011L, "Spain", "ESP-1975-2025", "Wheat",    "15",            "Wheat and products", 2511L,         NA_character_, NA_character_,   "tonnes", "E"
  )
  fl_keys <- c("year", "polity_code", "item_prod_code", "unit")
  expect_equal(
    canon(whep:::.production_flag_lookup(fl_in), fl_keys),
    canon(
      whep:::.production_flag_lookup(fl_in[rev(seq_len(nrow(fl_in))), ]),
      fl_keys
    )
  )
})

test_that("0-row, single-row, single-year, and NA/NaN/Inf edge cases behave cleanly", {
  empty_raw <- tibble::tibble(
    year = integer(0L),
    area = character(0L),
    area_code = integer(0L),
    item_prod = character(0L),
    item_prod_code = character(0L),
    item_cbs = character(0L),
    item_cbs_code = integer(0L),
    live_anim = character(0L),
    live_anim_code = character(0L),
    unit = character(0L),
    value = numeric(0L),
    source = character(0L),
    fao_flag = character(0L)
  )
  out0 <- suppressMessages(whep::build_primary_production(
    .raw_data = empty_raw
  ))
  expect_s3_class(out0, "tbl_df")
  expect_equal(nrow(out0), 0L)
  expect_true(all(
    c(
      "year",
      "polity_code",
      "area_code",
      "item_prod_code",
      "item_cbs_code",
      "unit",
      "value",
      "source",
      "fao_flag"
    ) %in%
      names(out0)
  ))

  out0_dup <- suppressMessages(
    whep::build_primary_production(
      .raw_data = empty_raw,
      show_duplicates = TRUE
    )
  )
  expect_equal(nrow(out0_dup), 0L)

  expect_equal(nrow(suppressMessages(whep:::.fix_production(empty_raw))), 0L)
  expect_equal(
    nrow(suppressMessages(whep:::.qc_production(empty_raw, smooth = TRUE))),
    0L
  )
  expect_equal(nrow(whep:::.dedup_production(empty_raw)), 0L)
  expect_equal(
    nrow(suppressMessages(whep:::.show_prod_duplicates(empty_raw))),
    0L
  )

  # 0-row fodder, livestock, slaughter, land, grassland, and historical helpers
  empty_fcl <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    item_prod_code = character(0L),
    unit = character(0L),
    value = numeric(0L)
  )
  dm0 <- whep:::.compute_dm_yield(
    empty_fcl,
    whep::items_prod_full,
    whep::biomass_coefs
  )
  expect_equal(nrow(dm0), 0L)

  i_fod0 <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    area = character(0L),
    item_prod = character(0L),
    item_prod_code = character(0L),
    element = character(0L),
    unit = character(0L),
    value = numeric(0L)
  )
  eu0 <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    area = character(0L),
    Name_Eurostat = character(0L),
    Label = character(0L),
    Unit = character(0L),
    value = numeric(0L)
  )
  expect_equal(
    nrow(whep:::.combine_fodder(
      i_fod0,
      eu0,
      dm0,
      whep::items_prod_full,
      whep::biomass_coefs
    )),
    0L
  )

  an1 <- dplyr::filter(whep::animals_codes, .data$item_cbs_code == 1068)
  fc0 <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    item_prod_code = character(0L),
    element = character(0L),
    unit = character(0L),
    value = numeric(0L)
  )
  st0 <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    item_cbs_code = numeric(0L),
    item_cbs = character(0L),
    value = numeric(0L)
  )
  cl0 <- whep:::.combine_livestock(fc0, st0, an1)
  expect_equal(nrow(cl0), 0L)
  expect_equal(
    nrow(whep:::.finalise_livestock(cl0, an1, whep::liv_lu_coefs)),
    0L
  )
  expect_equal(nrow(whep:::.drop_unreported_stock_tail(cl0)), 0L)
  expect_equal(
    nrow(whep:::.split_stock_share(tibble::tibble(
      year = integer(0L),
      polity_code = character(0L),
      item_prod_code = character(0L),
      value = numeric(0L),
      value_st = numeric(0L)
    ))),
    0L
  )
  expect_equal(
    nrow(whep:::.read_slaughter_raw(
      dplyr::mutate(fc0, area = character(0L)),
      whep:::.build_slaughter_map()
    )),
    0L
  )
  expect_equal(nrow(whep:::.compute_stock_shares(st0)), 0L)
  expect_equal(
    nrow(whep:::.carry_forward_shares(
      tibble::tibble(
        year = integer(0L),
        polity_code = character(0L),
        Item_Code = numeric(0L),
        item_cbs_code = numeric(0L),
        share = numeric(0L)
      ),
      2010L:2012L
    )),
    0L
  )

  la0 <- tibble::tibble(
    year = integer(0L),
    area = character(0L),
    polity_code = character(0L),
    Land_Use = character(0L),
    Area_Mha = numeric(0L)
  )
  expect_equal(nrow(whep:::.land_wide_from_areas(la0)), 0L)
  expect_equal(nrow(suppressMessages(whep:::.build_grassland(la0))), 0L)
  expect_equal(nrow(whep:::.fix_luh2_crop_collapse(la0)), 0L)
  expect_equal(
    nrow(suppressMessages(whep:::.extend_historical(
      empty_raw,
      tibble::tibble(year = 1950L:1961L),
      la0,
      backcast_method = "legacy"
    ))),
    0L
  )
  expect_equal(
    nrow(suppressMessages(whep:::.extend_historical(
      empty_raw,
      tibble::tibble(year = 1950L:1961L),
      la0,
      backcast_method = "ssm_proxy"
    ))),
    0L
  )
  expect_equal(nrow(whep:::.prepare_historical_production(NULL, 1950L)), 0L)
  expect_equal(
    nrow(whep:::.prepare_historical_production(empty_raw, 1950L)),
    0L
  )

  # Single-row / single-year build_primary_production with and without unc
  one_row <- tibble::tibble(
    year = 2010L,
    area = "Spain",
    area_code = 203L,
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    unit = "tonnes",
    value = 300,
    source = "FAOSTAT_prod",
    fao_flag = "A"
  )
  one_out <- suppressMessages(whep::build_primary_production(
    .raw_data = one_row
  ))
  expect_equal(nrow(one_out), 1L)
  expect_equal(one_out$value, 300)
  expect_identical(one_out$polity_code, "ESP-1800-2025")

  one_unc <- suppressMessages(
    whep::build_primary_production(
      .raw_data = one_row,
      include_uncertainty = TRUE
    )
  )
  expect_equal(nrow(one_unc), 1L)
  expect_true(one_unc$value_lower <= one_unc$value)
  expect_true(one_unc$value <= one_unc$value_upper)
  expect_gte(one_unc$value_sd_log, 0)

  # Scalar & small-helper edge cases
  expect_identical(
    whep:::.prod_resolve_polity_vec(integer(0L), integer(0L)),
    character(0L)
  )
  expect_identical(
    whep:::.prod_resolve_polity_vec(NA_integer_, 2010L),
    NA_character_
  )
  expect_identical(whep:::.prod_polity_to_legacy(character(0L)), integer(0L))
  expect_identical(whep:::.prod_polity_to_legacy("UNKNOWN-9999"), NA_integer_)
  expect_false(whep:::.any_blank_chr(character(0L)))
  expect_true(whep:::.any_blank_chr(c("a", "   ")))
  expect_true(whep:::.any_blank_chr(c("a", NA_character_)))
  expect_false(whep:::.is_contiguous_years(integer(0L)))
  expect_true(whep:::.is_contiguous_years(c(2010L, 2010L, 2011L)))
  expect_false(whep:::.is_contiguous_years(c(2010L, 2012L)))
  expect_true(is.na(whep:::.sum_if_any(c(NA_real_, NA_real_))))
  expect_equal(whep:::.sum_if_any(c(NA_real_, 5, 2)), 7)
  expect_equal(whep:::.sum_if_any(numeric(0L)), 0)
  expect_identical(
    whep:::.normalise_historical_code(c(" 15 ", "027", "abc", NA)),
    c("15", "27", "abc", NA_character_)
  )
  expect_identical(
    whep:::.format_adb_region_years(tibble::tibble(
      adb_region = c("ES", "ES", "ES", "FR", "FR", "IT"),
      year = c(2010L, 2011L, 2012L, 2010L, 2012L, 2015L)
    )),
    c("ES (2010-2012)", "FR (2010, 2012)", "IT (2015)")
  )

  # .impute_missing_values(): sumprod_cbs_ratio threshold, Multi_type guard,
  # group/unit exclusion, and yield_glo fallback when yield_c is NA.
  imp_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod, ~item_prod_code, ~unit,  ~group,               ~t,       ~fu,      ~yield_c, ~yield_glo, ~t_cbs, ~prod_cbs_ratio, ~sumprod_cbs_ratio, ~Multi_type, ~source,        ~source_yield_c,
    2010L, "ESP-1975-2025", "Wheat",    "15",            "t_ha", "Primary crops",      NA_real_, NA_real_, NA_real_, 2.5,        100,    0.8,             0.5,                NA_character_, NA_character_, NA_character_,
    2011L, "ESP-1975-2025", "Wheat",    "15",            "t_ha", "Primary crops",      NA_real_, NA_real_, 3.0,      2.5,        100,    0.8,             0.95,               NA_character_, NA_character_, "Original",
    2012L, "ESP-1975-2025", "Linseed",  "333",           "t_ha", "Primary crops",      NA_real_, NA_real_, 2.0,      2.0,        100,    0.8,             0.5,                "Multi",       NA_character_, "Original",
    2013L, "ESP-1975-2025", "Oil",      "257",           "t_ha", "Crop products",      100,      50,       2.0,      2.0,        100,    1.0,             1.0,                NA_character_, "FAOSTAT_prod", "Original",
    2014L, "ESP-1975-2025", "Beef",     "867",           "t_ha", "Livestock products", 100,      50,       2.0,      2.0,        100,    1.0,             1.0,                NA_character_, "FAOSTAT_prod", "Original"
  )
  imp_out <- whep:::.impute_missing_values(imp_in)
  # Only 2010 survives: CBS ratio imputed (sumprod < 0.9, Multi_type NA) with
  # yield_glo fallback -> t2 = 80, fu2 = 80 / 2.5 = 32.
  expect_equal(imp_out$year, 2010L)
  expect_equal(imp_out$t2, 80)
  expect_equal(imp_out$fu2, 32)
  expect_identical(imp_out$source, "imputed_cbs_ratio")
})

test_that("historical production ingestion filters bad values, reads csv/parquet, and aborts", {
  hist_df <- tibble::tribble(
    ~year, ~polity_code,    ~area,   ~item_prod_code, ~unit,    ~value,    ~source,
    1950L, "ESP-1939-1975", "Spain", " 15 ",          "tonnes", 100,       "mitchell",
    1950L, "ESP-1939-1975", "Spain", "15",            "tonnes", 200,       "historical_fao",
    1950L, "ESP-1939-1975", "Spain", "15",            "tonnes", NA_real_,  "mitchell",
    1950L, "ESP-1939-1975", "Spain", "15",            "tonnes", Inf,       "mitchell",
    1950L, "ESP-1939-1975", "Spain", "15",            "tonnes", NaN,       "mitchell",
    1951L, "ESP-1939-1975", "Spain", "15",            "tonnes", 300,       "",
    1955L, "ESP-1939-1975", "Spain", "15",            "tonnes", 400,       "mitchell"
  )
  res_df <- suppressMessages(
    whep:::.prepare_historical_production(hist_df, years = 1950L:1951L)
  )
  expect_equal(nrow(res_df), 2L)
  expect_equal(res_df$value[res_df$year == 1950L], 150)
  expect_identical(res_df$source[res_df$year == 1950L], "historical_fao")
  expect_identical(res_df$source[res_df$year == 1951L], "historical_unknown")
  expect_false(any(res_df$year == 1955L))

  # Offline CSV and Parquet round-trip produce identical normalized output
  clean_hist <- tibble::tibble(
    year = 1950L,
    polity_code = "ESP-1939-1975",
    area = "Spain",
    item_prod_code = "15",
    unit = "tonnes",
    value = 175,
    source = "mitchell"
  )
  csv_path <- withr::local_tempfile(fileext = ".csv")
  pq_path <- withr::local_tempfile(fileext = ".parquet")
  readr::write_csv(clean_hist, csv_path)
  nanoparquet::write_parquet(clean_hist, pq_path)

  from_df <- suppressMessages(whep:::.prepare_historical_production(
    clean_hist,
    1950L
  ))
  from_csv <- suppressMessages(whep:::.prepare_historical_production(
    csv_path,
    1950L
  ))
  from_pq <- suppressMessages(whep:::.prepare_historical_production(
    pq_path,
    1950L
  ))
  expect_identical(from_csv, from_df)
  expect_identical(from_pq, from_df)

  # Failure branches (cli_abort)
  expect_error(
    whep:::.prepare_historical_production(tibble::tibble(year = 1950L), 1950L),
    "missing required columns"
  )
  expect_error(
    whep:::.read_historical_production(123),
    "must be"
  )
  expect_error(
    whep:::.read_historical_production(c(csv_path, pq_path)),
    "must be"
  )
  expect_error(
    whep:::.read_historical_production(file.path(
      tempdir(),
      "does_not_exist_whep.csv"
    )),
    "does not exist"
  )
  txt_path <- withr::local_tempfile(fileext = ".txt")
  writeLines("a,b", txt_path)
  expect_error(
    whep:::.read_historical_production(txt_path),
    "parquet"
  )
})

test_that("argument validation, example mode, and carry-forward smoothing work", {
  expect_error(whep::build_primary_production(backcast_method = "bogus"))
  expect_error(whep::build_primary_production(gapfill_method = "bogus"))
  expect_error(whep::build_primary_production(federation_land = "bogus"))
  expect_error(whep::build_primary_production(land_method = "bogus"))
  expect_error(whep::build_primary_production(fodder_split = "bogus"))
  expect_error(whep::build_primary_production(meat_nes_backcast = "bogus"))
  expect_error(whep::build_primary_production(include_uncertainty = NA))
  expect_error(whep::build_primary_production(include_uncertainty = 1))
  expect_error(whep::build_primary_production(include_uncertainty = "yes"))

  # example = TRUE with and without uncertainty
  ex_std <- whep::build_primary_production(example = TRUE)
  expect_s3_class(ex_std, "tbl_df")
  expect_gt(nrow(ex_std), 0L)
  expect_false("value_lower" %in% names(ex_std))

  ex_unc <- whep::build_primary_production(
    example = TRUE,
    include_uncertainty = TRUE
  )
  expect_equal(nrow(ex_unc), nrow(ex_std))
  expect_true(all(
    c(
      "imputation_status",
      "value_sd_log",
      "value_lower",
      "value_upper"
    ) %in%
      names(ex_unc)
  ))
  has_sd <- !is.na(ex_unc$value_sd_log)
  expect_true(any(has_sd))
  expect_true(all(ex_unc$value_lower[has_sd] <= ex_unc$value[has_sd]))
  expect_true(all(ex_unc$value[has_sd] <= ex_unc$value_upper[has_sd]))
  expect_true(all(ex_unc$value_sd_log[has_sd] >= 0))

  # Warning when historical_data is passed alongside .raw_data, and smoothing
  # clears fao_flag on smoothed carry-forward tail rows.
  cf_raw <- tibble::tibble(
    year = 2005L:2014L,
    area = rep("Spain", 10L),
    area_code = rep(203L, 10L),
    item_prod = rep("Wheat", 10L),
    item_prod_code = rep("15", 10L),
    item_cbs = rep("Wheat and products", 10L),
    item_cbs_code = rep(2511L, 10L),
    live_anim = rep(NA_character_, 10L),
    live_anim_code = rep(NA_character_, 10L),
    unit = rep("tonnes", 10L),
    value = c(100, 110, 120, 130, 140, 150, 150, 150, 150, 150),
    source = rep("FAOSTAT_prod", 10L),
    fao_flag = rep("A", 10L)
  )
  expect_warning(
    res_sm <- suppressMessages(
      whep::build_primary_production(
        .raw_data = cf_raw,
        historical_data = tibble::tibble(year = 1950L),
        smooth_carry_forward = TRUE
      )
    ),
    "ignored"
  )
  expect_true(all(res_sm$fao_flag[res_sm$year <= 2009L] == "A"))
  expect_true(all(is.na(res_sm$fao_flag[res_sm$year >= 2010L])))
  expect_gt(res_sm$value[res_sm$year == 2014L], 150)

  # Internal helper arg_match abort guards
  expect_error(whep:::.combine_fodder(fodder_split = "bad"))
  expect_error(whep:::.combine_fodder(gapfill_method = "bad"))
  expect_error(whep:::.fill_fodder_gaps(gapfill_method = "bad"))
  expect_error(whep:::.combine_livestock(gapfill_method = "bad"))
  expect_error(whep:::.build_livestock_stocks(gapfill_method = "bad"))
  expect_error(whep:::.compute_yields(gapfill_method = "bad"))
  expect_error(whep:::.fill_yields(gapfill_method = "bad"))
  expect_error(whep:::.drop_meat_nes_backcast(tibble::tibble(), "bad"))
  expect_error(whep:::.read_land_areas(dependency_land = "bad"))
  expect_error(whep:::.read_land_areas(beyond_horizon = "bad"))
})

test_that("data.table vs tibble equivalence, immutability, and no selfref leaks hold", {
  raw_tb <- tibble::tribble(
    ~year, ~area,   ~area_code, ~polity_code,    ~item_prod,   ~item_prod_code, ~item_cbs,              ~item_cbs_code, ~live_anim,    ~live_anim_code, ~unit,    ~value, ~source,        ~fao_flag,
    1995L, "Spain", 203L,       "ESP-1975-2025", "Tea leaves", "667",           "Tea (including mate)", 2635L,          NA_character_, NA_character_,   "tonnes", 437,    "FAOSTAT_prod", "A",
    2010L, "Spain", 203L,       "ESP-1975-2025", "Rice",       "27",            "Rice and products",    2807L,          NA_character_, NA_character_,   "tonnes", 100,    "FAOSTAT_prod", "A",
    2010L, "Spain", 203L,       "ESP-1975-2025", "Rice",       "27",            "Rice and products",    2807L,          NA_character_, NA_character_,   "tonnes", 90,     "Estimated",    NA_character_
  )
  raw_dt <- data.table::as.data.table(raw_tb)
  raw_dt_snap <- data.table::copy(raw_dt)

  bpp_tb <- suppressMessages(whep::build_primary_production(.raw_data = raw_tb))
  bpp_dt <- suppressMessages(whep::build_primary_production(.raw_data = raw_dt))
  expect_identical(raw_dt, raw_dt_snap)
  expect_identical(bpp_dt, bpp_tb)
  expect_s3_class(bpp_dt, "tbl_df")
  expect_null(attr(bpp_dt, ".internal.selfref"))

  as_clean_tb <- function(x) {
    df <- as.data.frame(x)
    attr(df, "sorted") <- NULL
    attr(df, ".internal.selfref") <- NULL
    tibble::as_tibble(df)
  }

  dup_tb <- suppressMessages(whep:::.show_prod_duplicates(raw_tb))
  dup_dt <- suppressMessages(whep:::.show_prod_duplicates(raw_dt))
  expect_identical(raw_dt, raw_dt_snap)
  expect_equal(as_clean_tb(dup_dt), dup_tb)
  expect_null(attr(dup_tb, ".internal.selfref"))

  tea_tb <- suppressMessages(whep:::.correct_tea_final(raw_tb))
  tea_dt <- suppressMessages(whep:::.correct_tea_final(raw_dt))
  expect_identical(raw_dt, raw_dt_snap)
  expect_equal(as_clean_tb(tea_dt), tea_tb)

  rice_tb <- suppressMessages(whep:::.fix_rice_milled_equiv(raw_tb))
  rice_dt <- suppressMessages(whep:::.fix_rice_milled_equiv(raw_dt))
  expect_identical(raw_dt, raw_dt_snap)
  expect_equal(as_clean_tb(rice_dt), rice_tb)

  qc_tb <- suppressMessages(whep:::.qc_production(raw_tb))
  qc_dt <- suppressMessages(whep:::.qc_production(raw_dt))
  expect_identical(raw_dt, raw_dt_snap)
  expect_equal(as_clean_tb(qc_dt), qc_tb)
  expect_null(attr(qc_tb, ".internal.selfref"))

  land_tb <- tibble::tribble(
    ~year, ~area,   ~polity_code,    ~Land_Use, ~Area_Mha,
    2010L, "Spain", "ESP-1975-2025", "c3ann",   3.0,
    2010L, "Spain", "ESP-1975-2025", "pastr",   2.0
  )
  land_dt <- data.table::as.data.table(land_tb)
  land_snap <- data.table::copy(land_dt)
  lw_tb <- whep:::.land_wide_from_areas(land_tb)
  lw_dt <- whep:::.land_wide_from_areas(land_dt)
  expect_identical(land_dt, land_snap)
  expect_identical(lw_dt, lw_tb)
  expect_null(attr(lw_dt, ".internal.selfref"))

  gr_tb <- suppressMessages(whep:::.build_grassland(land_tb))
  gr_dt <- suppressMessages(whep:::.build_grassland(land_dt))
  expect_identical(land_dt, land_snap)
  expect_equal(as_clean_tb(gr_dt), gr_tb)
  expect_null(attr(gr_tb, ".internal.selfref"))
})

test_that("restricted-access provenance propagates across production builders", {
  mk_r <- function(df) {
    whep::whep_carry_access(
      dplyr::mutate(df, data_access = "restricted")
    ) |>
      dplyr::select(-"data_access")
  }

  raw_pub <- tibble::tribble(
    ~year, ~area,   ~area_code, ~polity_code,    ~item_prod,   ~item_prod_code, ~item_cbs,              ~item_cbs_code, ~live_anim,    ~live_anim_code, ~unit,    ~value, ~source,        ~fao_flag,
    1995L, "Spain", 203L,       "ESP-1975-2025", "Tea leaves", "667",           "Tea (including mate)", 2635L,          NA_character_, NA_character_,   "tonnes", 437,    "FAOSTAT_prod", "A",
    2010L, "Spain", 203L,       "ESP-1975-2025", "Rice",       "27",            "Rice and products",    2807L,          NA_character_, NA_character_,   "tonnes", 100,    "FAOSTAT_prod", "A",
    2010L, "Spain", 203L,       "ESP-1975-2025", "Rice",       "27",            "Rice and products",    2807L,          NA_character_, NA_character_,   "tonnes", 90,     "Estimated",    NA_character_
  )
  raw_r <- mk_r(raw_pub)
  expect_identical(whep::whep_data_access(raw_pub), "unknown")
  expect_identical(whep::whep_data_access(raw_r), "restricted")

  # End-to-end build_primary_production() modes
  expect_identical(
    whep::whep_data_access(
      suppressMessages(whep::build_primary_production(.raw_data = raw_pub))
    ),
    "unknown"
  )
  expect_identical(
    whep::whep_data_access(
      suppressMessages(whep::build_primary_production(.raw_data = raw_r))
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      suppressMessages(whep::build_primary_production(
        .raw_data = raw_r,
        include_uncertainty = TRUE
      ))
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      suppressMessages(whep::build_primary_production(
        .raw_data = raw_r,
        show_duplicates = TRUE
      ))
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      suppressMessages(whep::build_primary_production(
        .raw_data = raw_r,
        smooth_carry_forward = TRUE
      ))
    ),
    "restricted"
  )

  # Core fixes, QC, dedup, land, grassland, fodder, livestock, assembly
  expect_identical(
    whep::whep_data_access(suppressMessages(whep:::.fix_production(raw_r))),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(suppressMessages(whep:::.qc_production(raw_r))),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(whep:::.dedup_production(raw_r)),
    "restricted"
  )

  land_r <- mk_r(tibble::tibble(
    year = c(1960L, 1961L),
    area = c("Spain", "Spain"),
    polity_code = c("ESP-1939-1975", "ESP-1939-1975"),
    Land_Use = c("pastr", "pastr"),
    Area_Mha = c(4, 5)
  ))
  expect_identical(
    whep::whep_data_access(whep:::.land_wide_from_areas(land_r)),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(suppressMessages(whep:::.build_grassland(land_r))),
    "restricted"
  )

  fcl_r <- mk_r(tibble::tibble(
    year = c(2010L, 2010L),
    polity_code = c("ESP-1975-2025", "ESP-1975-2025"),
    item_prod = c("Wheat", "Wheat"),
    item_prod_code = c("15", "15"),
    unit = c("ha", "t"),
    value = c(100, 300),
    source = c("FAOSTAT_prod", "FAOSTAT_prod"),
    fao_flag = c("A", "A")
  ))
  dm_r <- whep:::.compute_dm_yield(
    fcl_r,
    whep::items_prod_full,
    whep::biomass_coefs
  )
  expect_identical(whep::whep_data_access(dm_r), "restricted")
  expect_identical(
    whep::whep_data_access(suppressMessages(whep:::.combine_primary_raw(
      fcl_r,
      fcl_r[0L, ]
    ))),
    "restricted"
  )

  i_fod_pub <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1975-2025",
    area = "Spain",
    item_prod = "Forage and silage, maize",
    item_prod_code = "636",
    element = "production",
    unit = "t",
    value = 500
  )
  eu_empty <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    area = character(0L),
    Name_Eurostat = character(0L),
    Label = character(0L),
    Unit = character(0L),
    value = numeric(0L)
  )
  expect_identical(
    whep::whep_data_access(whep:::.combine_fodder(
      i_fod_pub,
      eu_empty,
      dm_r,
      whep::items_prod_full,
      whep::biomass_coefs
    )),
    "restricted"
  )

  liv_r <- mk_r(tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1975-2025",
    item_cbs_code = 1068,
    item_cbs = "Ducks",
    value = 1000,
    source_value = "Original"
  ))
  expect_identical(
    whep::whep_data_access(
      whep:::.finalise_livestock(liv_r, whep::animals_codes, whep::liv_lu_coefs)
    ),
    "restricted"
  )

  sl_r <- mk_r(tibble::tibble(
    year = 2010L,
    area = "Spain",
    polity_code = "ESP-1975-2025",
    item_prod_code = "1069",
    element = "Producing Animals/Slaughtered",
    unit = "An",
    value = 500
  ))
  expect_identical(
    whep::whep_data_access(suppressMessages(whep:::.build_livestock_slaughter(
      sl_r
    ))),
    "restricted"
  )

  # Mocked .read_fodder_euadb propagates restricted provenance
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      mk_r(tibble::tibble(
        Year = 2010L,
        Region = "ES",
        Crop = whep::crops_eurostat$Crop[[1L]],
        Label = "Area",
        Unit = "Mha",
        Value = 0.01
      ))
    },
    .package = "whep"
  )
  expect_identical(
    whep::whep_data_access(whep:::.read_fodder_euadb(years = 2010L)),
    "restricted"
  )
})

test_that("mocked external readers and end-to-end .read_production work offline", {
  # 1. .read_cbs_production averages across 4 mocked extracts and toggles attrs
  testthat::local_mocked_bindings(
    .extract_cb = function(pin, years = NULL, elements = NULL) {
      val <- if (identical(pin, "faostat-fbs-new")) 120 else 80
      tibble::tibble(
        area = "Spain",
        area_code = 203L,
        year = 2010L,
        item_cbs = "Wheat and products",
        item_cbs_code = 2511L,
        element = c("production", "import"),
        value = c(val, 50)
      )
    },
    .package = "whep"
  )
  cbs_keep <- suppressMessages(
    whep:::.with_prod_extracts(TRUE, whep:::.read_cbs_production(years = 2010L))
  )
  expect_equal(cbs_keep$t_cbs, 90)
  expect_setequal(
    names(attr(cbs_keep, ".cb_extracts")),
    c("fbs_new", "fbs_old", "cbs_crops", "cbs_animals")
  )
  cbs_drop <- suppressMessages(
    whep:::.with_prod_extracts(
      FALSE,
      whep:::.read_cbs_production(years = 2010L)
    )
  )
  expect_null(attr(cbs_drop, ".cb_extracts"))

  # 2. .read_fao_crop_liv pushes column/element filter and preserves fao_flag
  seen_fcl <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      seen_fcl$spec <- whep:::.read_pushdown_env$spec
      data.table::data.table(
        `Item Code` = c(15L, 15L),
        Item = c("Wheat", "Wheat"),
        `Area Code` = c(203L, 203L),
        Unit = c("ha", "t"),
        Element = c("Area harvested", "Production"),
        Year = c(2010L, 2010L),
        Value = c(100, 300),
        Flag = c("A", "A")
      )
    },
    .package = "whep"
  )
  fcl_out <- suppressMessages(whep:::.read_fao_crop_liv(years = 2010L))
  expect_true("Flag" %in% seen_fcl$spec$col_select)
  expect_true(all(fcl_out$fao_flag == "A"))
  expect_true(all(fcl_out$polity_code == "ESP-1800-2025"))

  # 3. .read_livestock_stocks filters Stocks + FAO TIER 1 only
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::data.table(
        `Item Code` = c(960L, 960L, 960L),
        Item = rep("Cattle, dairy", 3L),
        `Area Code` = rep(203L, 3L),
        Unit = rep("Head", 3L),
        Element = c("Stocks", "Emissions", "Stocks"),
        Year = rep(2010L, 3L),
        Value = c(500, 999, 777),
        Source = c("FAO TIER 1", "FAO TIER 1", "OTHER")
      )
    },
    .package = "whep"
  )
  st_out <- whep:::.read_livestock_stocks(years = 2010L)
  expect_equal(nrow(st_out), 1L)
  expect_equal(st_out$value, 500)

  # 4. .read_land_areas: year > 1849, dependency_land sovereign conservation,
  #    and beyond_horizon = "error" / "hold_last"
  luh_raw <- data.table::data.table(
    ISO3 = c("ESP", "ESP", "GBR", "JEY"),
    Year = c(1849L, 1850L, 1850L, 1850L),
    Land_Use = rep("c3ann", 4L),
    Area_Mha = c(5, 10, 20, 0.5)
  )
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::copy(luh_raw)
    },
    .package = "whep"
  )
  la_drop <- suppressMessages(suppressWarnings(
    whep:::.read_land_areas(years = 1849L:1850L, dependency_land = "drop")
  ))
  la_sov <- suppressMessages(
    whep:::.read_land_areas(years = 1849L:1850L, dependency_land = "sovereign")
  )
  expect_false(any(la_drop$year <= 1849L))
  expect_equal(la_drop$Area_Mha[la_drop$iso3c == "GBR"], 20)
  expect_equal(la_sov$Area_Mha[la_sov$iso3c == "GBR"], 20.5)

  expect_error(
    suppressMessages(
      whep:::.read_land_areas(
        years = 1850L:1852L,
        dependency_land = "sovereign",
        beyond_horizon = "error"
      )
    )
  )
  la_hold <- suppressMessages(suppressWarnings(
    whep:::.read_land_areas(
      years = 1850L:1851L,
      dependency_land = "sovereign",
      beyond_horizon = "hold_last"
    )
  ))
  expect_identical(as.integer(attr(la_hold, "held_years")), 1851L)
  expect_true(1851L %in% la_hold$year)

  # 5. .read_int_yields filters NA, 0, >= 100, and >= 1962 rows
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::data.table(
        year = c(1950, 1951, 1952, 1953, 1962),
        area_code = rep(203L, 5L),
        item_code = rep(15L, 5L),
        yield = c(1.5, 0, 120, NA_real_, 2.0)
      )
    },
    .package = "whep"
  )
  iy_filt <- suppressMessages(whep:::.read_int_yields(years = 1950L:1962L))
  expect_equal(nrow(iy_filt), 1L)
  expect_equal(iy_filt$year, 1950)
  expect_equal(iy_filt$yield, 1.5)

  # 6. End-to-end .read_production(2010, 2010) with mocked raw readers covering
  #    crops + livestock + grassland verifies tonnes == ha * t_ha and trimming.
  testthat::local_mocked_bindings(
    .read_cbs_production = function(years = NULL, elements = NULL) {
      out <- data.table::data.table(
        year = c(2010L, 2011L),
        polity_code = rep("ESP-1975-2025", 2L),
        item_cbs_code = c(2511, 2511),
        item_cbs = rep("Wheat and products", 2L),
        t_cbs = c(300, 330)
      )
      if (isTRUE(whep:::.prod_build_opts$extracts)) {
        attr(out, ".cb_extracts") <- list(ok = TRUE)
      }
      out
    },
    .read_fao_crop_liv = function(years = NULL) {
      data.table::data.table(
        year = c(2010L, 2010L, 2010L, 2010L, 2011L, 2011L),
        area = rep("Spain", 6L),
        area_code = rep(203L, 6L),
        polity_code = rep("ESP-1975-2025", 6L),
        item_prod = c(
          "Wheat",
          "Wheat",
          "Ducks",
          "Meat of ducks, fresh or chilled",
          "Wheat",
          "Wheat"
        ),
        item_prod_code = c("15", "15", "1068", "1069", "15", "15"),
        element = c(
          "Area harvested",
          "Production",
          "Stocks",
          "Production",
          "Area harvested",
          "Production"
        ),
        unit = c("ha", "t", "An", "t", "ha", "t"),
        value = c(100, 300, 1000, 25, 110, 330),
        fao_flag = c("A", "A", NA_character_, "A", "A", "A")
      )
    },
    .build_fodder = function(
      fao_crop_liv,
      years = NULL,
      fodder_split = "fao_mix"
    ) {
      fao_crop_liv[0L]
    },
    .read_livestock_stocks = function(years = NULL) {
      data.table::data.table(
        year = 2010L,
        area = "Spain",
        area_code = 203L,
        polity_code = "ESP-1975-2025",
        item_cbs_code = 1068,
        item_cbs = "Ducks",
        value = 1000
      )
    },
    .read_land_areas = function(years = NULL, ...) {
      data.table::data.table(
        year = c(2010L, 2011L),
        area = c("Spain", "Spain"),
        area_code = c(203L, 203L),
        polity_code = c("ESP-1975-2025", "ESP-1975-2025"),
        Land_Use = c("pastr", "pastr"),
        Area_Mha = c(2.0, 2.1)
      )
    },
    .read_int_yields = function(years = NULL) {
      data.table::data.table(
        year = numeric(0L),
        polity_code = character(0L),
        item_prod_code = character(0L),
        yield = numeric(0L),
        yield_spike_replaced = logical(0L),
        area_code = integer(0L)
      )
    },
    .package = "whep"
  )
  rp_out <- suppressMessages(whep:::.read_production(2010L, 2010L))
  expect_true(all(rp_out$year == 2010L))
  expect_identical(attr(rp_out, ".cb_extracts"), list(ok = TRUE))
  rp_wheat <- rp_out[rp_out$item_prod_code == "15", ]
  expect_equal(
    rp_wheat$value[rp_wheat$unit == "tonnes"],
    rp_wheat$value[rp_wheat$unit == "ha"] *
      rp_wheat$value[rp_wheat$unit == "t_ha"],
    tolerance = 1e-12
  )
  expect_equal(
    rp_out$value[rp_out$item_prod_code == "3001" & rp_out$unit == "ha"],
    2.0e6
  )
})


# -- Bugfix regression tests (PR #2173 inventory) ------------------------------

test_that(".add_historical_yields and .finalise_primary handle absent units", {
  iy0 <- data.table::data.table(
    year = numeric(0L),
    polity_code = character(0L),
    item_prod_code = character(0L),
    yield = numeric(0L),
    yield_spike_replaced = logical(0L)
  )

  # Grassland-only (ha without tonnes)
  gr <- tibble::tibble(
    year = 2010L,
    area = "Spain",
    polity_code = "ESP-1975-2025",
    item_prod = "Pasture",
    item_prod_code = "3001",
    item_cbs = "Grassland",
    item_cbs_code = 3000L,
    land_use = NA_character_,
    unit = "ha",
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    value = 1000,
    source = "LUH2_grassland"
  )
  w_gr <- suppressMessages(whep:::.add_historical_yields(gr, iy0))
  expect_equal(w_gr$ha, 1000)
  expect_true(is.na(w_gr$tonnes))
  expect_true(is.na(w_gr$t_ha))

  # Livestock-only (heads without ha or tonnes)
  lv <- dplyr::mutate(
    gr,
    item_prod = "Ducks",
    item_prod_code = "1068",
    item_cbs = "Ducks",
    item_cbs_code = 1068L,
    unit = "heads",
    value = 500,
    source = "FAOSTAT_prod"
  )
  w_lv <- suppressMessages(whep:::.add_historical_yields(lv, iy0))
  expect_equal(w_lv$heads, 500)
  expect_true(is.na(w_lv$ha))
  expect_true(is.na(w_lv$tonnes))

  # Tonnes-only (tonnes without ha)
  tn <- dplyr::mutate(
    gr,
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    unit = "tonnes",
    value = 300,
    source = "FAOSTAT_prod"
  )
  w_tn <- suppressMessages(whep:::.add_historical_yields(tn, iy0))
  expect_equal(w_tn$tonnes, 300)
  expect_true(is.na(w_tn$ha))

  # .finalise_primary on subset of unit columns and on 0 unit columns
  w_crop <- tibble::tibble(
    year = 2010L,
    area = "Spain",
    polity_code = "ESP-1975-2025",
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    source = "FAOSTAT_prod",
    ha = 10,
    tonnes = 30,
    t_ha = 3
  )
  fin_crop <- suppressMessages(whep:::.finalise_primary(w_crop))
  expect_equal(nrow(fin_crop), 3L)
  expect_setequal(as.character(fin_crop$unit), c("ha", "tonnes", "t_ha"))

  w_none <- dplyr::select(w_crop, -ha, -tonnes, -t_ha)
  fin_none <- suppressMessages(whep:::.finalise_primary(w_none))
  expect_equal(nrow(fin_none), 0L)
  expect_true(all(
    c("year", "polity_code", "unit", "value", "source") %in%
      names(fin_none)
  ))
})

test_that("build_primary_production handles 0-row .raw_data with uncertainty", {
  empty_raw <- tibble::tibble(
    year = integer(0L),
    area = character(0L),
    area_code = integer(0L),
    item_prod = character(0L),
    item_prod_code = character(0L),
    item_cbs = character(0L),
    item_cbs_code = integer(0L),
    live_anim = character(0L),
    live_anim_code = character(0L),
    unit = character(0L),
    value = numeric(0L),
    source = character(0L),
    fao_flag = character(0L)
  )
  out <- suppressMessages(
    whep::build_primary_production(
      .raw_data = empty_raw,
      include_uncertainty = TRUE
    )
  )
  expect_equal(nrow(out), 0L)
  expect_true(all(
    c("imputation_status", "value_sd_log", "value_lower", "value_upper") %in%
      names(out)
  ))
})

test_that(".read_int_yields ignores NA elements inside years", {
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      data.table::data.table(
        year = c(1950, 1951),
        area_code = c(203L, 203L),
        item_code = c(15L, 15L),
        yield = c(1.5, 1.6)
      )
    },
    .package = "whep"
  )
  out <- suppressMessages(
    whep:::.read_int_yields(years = c(1950L, NA_integer_))
  )
  expect_equal(nrow(out), 1L)
  expect_equal(out$year, 1950)
  expect_equal(out$yield, 1.5)
})

test_that(".flax_to_fibre_basis handles NA years and clears flag on NA value", {
  dt_na_yr <- data.table::data.table(
    area_code = c(203L, 68L),
    year = c(2000L, NA_integer_),
    item_prod_code = c(15L, 771L),
    element = c("Production", "Production"),
    value = c(100, 200),
    fao_flag = c("A", "A")
  )
  span_mask <- whep:::.flax_straw_rows(dt_na_yr)
  expect_false(anyNA(span_mask))
  expect_identical(span_mask, c(FALSE, FALSE))
  out_na_yr <- whep:::.flax_to_fibre_basis(data.table::copy(dt_na_yr))
  expect_equal(out_na_yr$value, c(100, 200))

  dt_mix <- data.table::data.table(
    area_code = c(68L, 68L, 68L),
    year = c(2000L, NA_integer_, 2001L),
    item_prod_code = c(771L, 771L, 771L),
    element = c("Production", "Production", "Production"),
    value = c(100, 200, NA_real_),
    fao_flag = c("A", "A", "A")
  )
  testthat::local_mocked_bindings(
    .read_flax_fibre_old = function() {
      data.table::data.table(
        area_code = c(68L, 68L),
        year = c(2000L, 2001L),
        fibre_t = c(20, 25)
      )
    },
    .package = "whep"
  )
  out_mix <- suppressMessages(
    whep:::.flax_to_fibre_basis(data.table::copy(dt_mix))
  )
  expect_equal(out_mix$value, c(20, 200, 25))
  expect_true(is.na(out_mix$fao_flag[1L]))
  expect_equal(out_mix$fao_flag[2L], "A")
  expect_true(is.na(out_mix$fao_flag[3L]))
  expect_message(
    whep:::.flax_to_fibre_basis(data.table::copy(dt_mix)),
    "Putting 2 straw-basis flax 771 rows"
  )
})

test_that("CBS ratio masks zero-denominator Inf and filters non-finite t2", {
  df <- tibble::tibble(
    year = c(2010L, 2011L),
    polity_code = "ESP-1975-2025",
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    unit = "t_ha",
    group = "Crops",
    t = c(100, NA_real_),
    fu = c(50, NA_real_),
    yield_c = c(2, 2),
    yield_glo = c(2, 2),
    t_cbs = c(0, 50),
    source = c("FAOSTAT_prod", NA_character_),
    source_yield_c = "Original",
    Multi_type = NA_character_,
    flag_t = c("A", NA_character_),
    flag_fu = c("A", NA_character_)
  )
  rat <- whep:::.compute_cbs_ratios(df)
  expect_false(any(is.infinite(rat$prod_cbs_ratio)))
  imp <- whep:::.impute_missing_values(rat)
  expect_true(all(is.finite(imp$t2)))
  expect_false(any(imp$year == 2011L))

  # Direct non-finite t2 guard in .impute_missing_values
  df_inf <- dplyr::mutate(
    df,
    prod_cbs_ratio = c(Inf, Inf),
    sumprod_cbs_ratio = c(0, 0)
  )
  imp_inf <- whep:::.impute_missing_values(df_inf)
  expect_true(all(is.finite(imp_inf$t2)))

  # Scoped yield chain with off-window zero t_cbs
  pr <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod, ~item_prod_code, ~unit, ~value, ~source,        ~fao_flag,
    2010L, "ESP-1975-2025", "Wheat",    "15",            "ha",  50,     "FAOSTAT_prod", "A",
    2010L, "ESP-1975-2025", "Wheat",    "15",            "t",   100,    "FAOSTAT_prod", "A",
    2011L, "ESP-1975-2025", "Barley",   "44",            "ha",  10,     "FAOSTAT_prod", "A",
    2011L, "ESP-1975-2025", "Barley",   "44",            "t",   20,     "FAOSTAT_prod", "A"
  )
  cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~item_cbs,             ~t_cbs,
    2010L, "ESP-1975-2025", 2511L,          "Wheat and products",  0,
    2011L, "ESP-1975-2025", 2511L,          "Wheat and products",  50,
    2011L, "ESP-1975-2025", 2513L,          "Barley and products", 20
  )
  sc_out <- suppressMessages(
    whep:::.compute_yields(pr, cbs, target_years = 2011L)
  )
  expect_true(all(is.finite(sc_out$t2)))
  expect_false(any(sc_out$item_prod_code == "15"))
})

test_that(".assemble_production_raw drops NaN, Inf, and zero animal stocks", {
  ya <- tibble::tibble(
    year = c(2010L, 2011L, 2012L),
    area = "Spain",
    polity_code = "ESP-1975-2025",
    item_prod = "Meat of cattle with the bone, fresh or chilled",
    item_prod_code = "867",
    live_anim = "Cattle",
    live_anim_code = "866",
    unit = "t_head",
    t = c(100, 100, 100),
    t2 = c(100, 100, 100),
    fu2 = c(NA_real_, 0, Inf),
    yield = c(0.2, 0.2, 0.2),
    source = "FAOSTAT_prod",
    flag_t = "A",
    flag_fu = NA_character_
  )
  out <- suppressMessages(whep:::.assemble_production_raw(ya))
  stock_rows <- out[out$unit %in% c("heads", "LU"), ]
  expect_equal(nrow(stock_rows), 0L)
  expect_true(all(is.finite(out$value) & out$value != 0))
})

test_that(".add_historical_yields preserves tonnes when ha is zero", {
  iy0 <- data.table::data.table(
    year = numeric(0L),
    polity_code = character(0L),
    item_prod_code = character(0L),
    yield = numeric(0L),
    yield_spike_replaced = logical(0L)
  )
  df <- tibble::tibble(
    year = c(1961L, 1961L),
    area = "Spain",
    polity_code = "ESP-1975-2025",
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    land_use = "Cropland",
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    unit = c("ha", "tonnes"),
    value = c(0, 100),
    source = "FAOSTAT_prod"
  )
  out <- suppressMessages(whep:::.add_historical_yields(df, iy0))
  expect_equal(out$tonnes, 100)
  expect_true(is.na(out$t_ha))
  expect_false(any(is.nan(out$tonnes) | is.infinite(out$t_ha)))
})

test_that(".calculate_raw_yields sums duplicate crops and drops phantom rows", {
  pr <- tibble::tibble(
    year = c(2010L, 2010L),
    polity_code = "ESP-1975-2025",
    item_prod = "Wheat",
    item_prod_code = "15",
    unit = c("ha", "t"),
    value = c(100, 300),
    source = "FAOSTAT_prod",
    fao_flag = c("A", "A")
  )
  # Duplicate crop rows: must sum values and fold flags, never count rows
  pr_dup <- dplyr::bind_rows(
    pr,
    dplyr::mutate(pr, fao_flag = c("A", "E"))
  )
  out_dup <- expect_no_warning(
    whep:::.calculate_raw_yields(pr_dup, whep::items_prod_full)
  )
  expect_equal(nrow(out_dup), 1L)
  expect_false(anyNA(out_dup$polity_code))
  expect_equal(out_dup$fu, 200)
  expect_equal(out_dup$t, 600)
  expect_equal(out_dup$flag_fu, "A")
  expect_true(is.na(out_dup$flag_t))

  # Empty and crop-only inputs produce zero phantom NA-polity rows
  out_empty <- whep:::.calculate_raw_yields(pr[0L, ], whep::items_prod_full)
  expect_equal(nrow(out_empty), 0L)
  out_crop <- whep:::.calculate_raw_yields(pr, whep::items_prod_full)
  expect_equal(nrow(out_crop), 1L)
  expect_false(anyNA(out_crop$polity_code))
})

test_that(".build_double_combined handles NA fu and all-NA t cleanly", {
  dbl3 <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod,           ~item_prod_code, ~Multi_type, ~unit,  ~t,  ~fu, ~yield_c,
    2010L, "ESP-1975-2025", "Linseed",            "333",           "Primary",   "t_ha", 100, 50,  2,
    2010L, "ESP-1975-2025", "Flax, raw or retted","771",           "Multi",     "t_ha", 30,  50,  0.6,
    2010L, "ESP-1975-2025", "Flax, raw or retted","771",           "Multi",     "t_ha", 20,  NA,  NA
  )
  comb3 <- dplyr::filter(
    whep:::.build_double_combined(dbl3, whep::primary_double),
    .double_combined
  )
  expect_equal(comb3$t, 150)
  expect_equal(comb3$fu, 50)

  dbl_na_t <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod,           ~item_prod_code, ~Multi_type, ~unit,  ~t,       ~fu, ~yield_c,
    2010L, "ESP-1975-2025", "Linseed",            "333",           "Primary",   "t_ha", NA_real_, 50,  NA_real_,
    2010L, "ESP-1975-2025", "Flax, raw or retted","771",           "Multi",     "t_ha", NA_real_, 50,  NA_real_
  )
  comb_na <- dplyr::filter(
    whep:::.build_double_combined(dbl_na_t, whep::primary_double),
    .double_combined
  )
  expect_true(is.na(comb_na$t))
  expect_equal(nrow(whep:::.deduplicate_doubles(comb_na)), 0L)
})

test_that(".fix_luh2_crop_collapse avoids NaN and false non-consecutive alert", {
  # (a) NA neighbors for c3per must not overwrite finite value with NaN
  luh_na <- tibble::tribble(
    ~year, ~area,   ~polity_code,    ~Land_Use, ~Area_Mha,
    1950L, "Spain", "ESP-1940-1975", "c3ann",   10.0,
    1951L, "Spain", "ESP-1940-1975", "c3ann",   0.001,
    1952L, "Spain", "ESP-1940-1975", "c3ann",   12.0,
    1950L, "Spain", "ESP-1940-1975", "c3per",   NA_real_,
    1951L, "Spain", "ESP-1940-1975", "c3per",   0.001,
    1952L, "Spain", "ESP-1940-1975", "c3per",   NA_real_
  )
  out_na <- suppressMessages(whep:::.fix_luh2_crop_collapse(luh_na))
  expect_equal(
    out_na$Area_Mha[out_na$year == 1951L & out_na$Land_Use == "c3ann"],
    11.0
  )
  expect_equal(
    out_na$Area_Mha[out_na$year == 1951L & out_na$Land_Use == "c3per"],
    0.001
  )
  expect_false(any(is.nan(out_na$Area_Mha)))

  # (b) Non-consecutive years must neither modify data nor log a repair
  luh_gap <- tibble::tibble(
    year = c(1950L, 1955L, 1960L),
    area = "Spain",
    polity_code = "ESP-1940-1975",
    Land_Use = "c3ann",
    Area_Mha = c(10, 0.001, 10)
  )
  out_gap <- expect_no_message(whep:::.fix_luh2_crop_collapse(luh_gap))
  expect_equal(out_gap$Area_Mha, c(10, 0.001, 10))
})

test_that(".fill_fodder_gaps joins items_prod by item_prod_code not name", {
  i_fod <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1975-2025",
    area = "Spain",
    item_prod = "Maize for forage+silage",
    item_prod_code = "636",
    element = "production",
    unit = "t",
    value = 1000
  )
  eu0 <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    area = character(0L),
    Name_Eurostat = character(0L),
    Label = character(0L),
    Unit = character(0L),
    value = numeric(0L)
  )
  dm1 <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1975-2025",
    ha = 100,
    dm = 250,
    yield_dm = 10
  )
  out_var <- whep:::.combine_fodder(
    i_fod,
    eu0,
    dm1,
    whep::items_prod_full,
    whep::biomass_coefs
  )
  out_can <- whep:::.combine_fodder(
    dplyr::mutate(i_fod, item_prod = "Forage and silage, maize"),
    eu0,
    dm1,
    whep::items_prod_full,
    whep::biomass_coefs
  )
  expect_equal(nrow(out_var), 2L)
  expect_equal(out_var$value, out_can$value)
  expect_equal(out_var$unit, out_can$unit)
})

test_that("production helpers preserve restricted-access provenance", {
  mk_r <- function(df) {
    whep::whep_carry_access(
      dplyr::mutate(df, data_access = "restricted")
    ) |>
      dplyr::select(-"data_access")
  }
  mk_r_dt <- function(dt) {
    whep::whep_carry_access(
      dt,
      tibble::tibble(data_access = "restricted")
    )
  }

  # 1. .read_cbs_production
  cbs_out <- testthat::with_mocked_bindings(
    .extract_cb = function(alias, years = NULL, elements = NULL) {
      if (alias == "faostat-fbs-new") {
        mk_r(tibble::tibble(
          year = 2010L,
          area = "Spain",
          area_code = 203L,
          item_cbs = "Wheat and products",
          item_cbs_code = 2511L,
          element = "production",
          value = 300
        ))
      } else {
        tibble::tibble(
          year = integer(0L),
          area = character(0L),
          area_code = integer(0L),
          item_cbs = character(0L),
          item_cbs_code = integer(0L),
          element = character(0L),
          value = numeric(0L)
        )
      }
    },
    .package = "whep",
    code = suppressMessages(whep:::.read_cbs_production(years = 2010L))
  )
  expect_identical(whep::whep_data_access(cbs_out), "restricted")

  # 2. .read_fao_crop_liv
  fcl_out <- testthat::with_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      mk_r_dt(data.table::data.table(
        `Item Code` = 15L,
        Item = "Wheat",
        `Area Code` = 203L,
        Unit = "t",
        Element = "Production",
        Year = 2010L,
        Value = 300,
        Flag = "A"
      ))
    },
    .package = "whep",
    code = suppressMessages(whep:::.read_fao_crop_liv(years = 2010L))
  )
  expect_identical(whep::whep_data_access(fcl_out), "restricted")

  # 3. .read_fodder_old
  fod_out <- testthat::with_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      mk_r_dt(data.table::data.table(
        AreaCode = 203L,
        ItemCode = 636L,
        ItemName = "Forage and silage, maize",
        Year = 2010L,
        Value = 100
      ))
    },
    .package = "whep",
    code = suppressMessages(whep:::.read_fodder_old(years = 2010L))
  )
  expect_identical(whep::whep_data_access(fod_out), "restricted")

  # 4. .read_livestock_stocks
  lst_out <- testthat::with_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      mk_r_dt(data.table::data.table(
        `Item Code` = 960L,
        Item = "Cattle, dairy",
        `Area Code` = 203L,
        Unit = "Head",
        Element = "Stocks",
        Year = 2010L,
        Value = 500,
        Source = "FAO TIER 1"
      ))
    },
    .package = "whep",
    code = suppressMessages(whep:::.read_livestock_stocks(years = 2010L))
  )
  expect_identical(whep::whep_data_access(lst_out), "restricted")

  # 5. .read_land_areas
  la_out <- testthat::with_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      mk_r_dt(data.table::data.table(
        ISO3 = "ESP",
        Year = 1950L,
        Land_Use = "c3ann",
        Area_Mha = 10
      ))
    },
    .package = "whep",
    code = suppressMessages(whep:::.read_land_areas(years = 1950L))
  )
  expect_identical(whep::whep_data_access(la_out), "restricted")

  # 6. .read_int_yields
  iy_out <- testthat::with_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      mk_r_dt(data.table::data.table(
        year = 1950,
        area_code = 203L,
        item_code = 15L,
        yield = 1.5
      ))
    },
    .package = "whep",
    code = suppressMessages(whep:::.read_int_yields(years = 1950L))
  )
  expect_identical(whep::whep_data_access(iy_out), "restricted")

  # 7. .combine_livestock (from either fao_combined or fao_stocks)
  fc_pub <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1975-2025",
    item_prod_code = "866",
    element = "Stocks",
    unit = "An",
    value = 1000
  )
  fs_pub <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1975-2025",
    item_cbs_code = 960,
    item_cbs = "Cattle, dairy",
    value = 400
  )
  expect_identical(
    whep::whep_data_access(
      whep:::.combine_livestock(mk_r(fc_pub), fs_pub, whep::animals_codes)
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      whep:::.combine_livestock(fc_pub, mk_r(fs_pub), whep::animals_codes)
    ),
    "restricted"
  )

  # 8. .calculate_raw_yields, .compute_yields (full & scoped), .fill_yields
  pr_pub <- tibble::tibble(
    year = c(2010L, 2010L),
    polity_code = "ESP-1975-2025",
    item_prod = "Wheat",
    item_prod_code = "15",
    unit = c("ha", "t"),
    value = c(100, 300),
    source = "FAOSTAT_prod",
    fao_flag = "A"
  )
  cb_pub <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1975-2025",
    item_cbs_code = 2511L,
    item_cbs = "Wheat and products",
    t_cbs = 300
  )
  ry_r <- whep:::.calculate_raw_yields(mk_r(pr_pub), whep::items_prod_full)
  expect_identical(whep::whep_data_access(ry_r), "restricted")
  expect_identical(
    whep::whep_data_access(
      suppressMessages(whep:::.compute_yields(mk_r(pr_pub), cb_pub))
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      suppressMessages(whep:::.compute_yields(pr_pub, mk_r(cb_pub)))
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      suppressMessages(
        whep:::.compute_yields(mk_r(pr_pub), cb_pub, target_years = 2010L)
      )
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      suppressMessages(
        whep:::.compute_yields(pr_pub, mk_r(cb_pub), target_years = 2010L)
      )
    ),
    "restricted"
  )
  ry_pub <- dplyr::mutate(
    whep:::.calculate_raw_yields(pr_pub, whep::items_prod_full),
    Multi_type = NA_character_
  )
  expect_identical(
    whep::whep_data_access(
      whep:::.fill_yields(ry_pub, whep::items_prod_full, mk_r(cb_pub))
    ),
    "restricted"
  )

  # 9. .prepare_historical_production (non-empty and empty-after-filter)
  hp_in <- mk_r(tibble::tibble(
    year = 1950L,
    polity_code = "ESP-1940-1975",
    item_prod_code = "15",
    unit = "tonnes",
    value = 500,
    source = "mitchell"
  ))
  expect_identical(
    whep::whep_data_access(
      suppressMessages(whep:::.prepare_historical_production(hp_in, 1950L))
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      suppressMessages(whep:::.prepare_historical_production(hp_in, 1900L))
    ),
    "restricted"
  )

  # 10. .add_federation_land_rows and .extend_historical (restricted land)
  land_rus <- mk_r(tibble::tibble(
    year = c(1960L, 1961L),
    area = "Russian Federation",
    polity_code = "RUS-1991-2025",
    iso3c = "RUS",
    Land_Use = "c3ann",
    Area_Mha = c(10, 11)
  ))
  fed_out <- suppressMessages(
    whep:::.add_federation_land_rows(
      land_rus,
      area_key = "polity_code",
      federation_land = "successor_union"
    )
  )
  expect_identical(whep::whep_data_access(fed_out), "restricted")

  pr_ext <- tibble::tibble(
    year = 1961L,
    area = "Spain",
    polity_code = "ESP-1940-1975",
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    unit = "ha",
    value = 100,
    source = "FAOSTAT_prod"
  )
  land_esp <- mk_r(tibble::tibble(
    year = c(1960L, 1961L),
    area = "Spain",
    polity_code = "ESP-1940-1975",
    iso3c = "ESP",
    Land_Use = "c3ann",
    Area_Mha = c(10, 11)
  ))
  ext_out <- suppressMessages(
    whep:::.extend_historical(
      pr_ext,
      tibble::tibble(year = 1960L:1961L),
      land_esp
    )
  )
  expect_identical(whep::whep_data_access(ext_out), "restricted")

  # 11. .add_historical_yields (from either df or int_yields)
  hy_df <- tibble::tibble(
    year = c(1961L, 1961L),
    area = "Spain",
    polity_code = "ESP-1940-1975",
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    land_use = "Cropland",
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    unit = c("ha", "tonnes"),
    value = c(100, 200),
    source = "FAOSTAT_prod"
  )
  hy_iy <- data.table::data.table(
    year = 1961,
    polity_code = "ESP-1940-1975",
    item_prod_code = "15",
    yield = 2.0,
    yield_spike_replaced = FALSE
  )
  expect_identical(
    whep::whep_data_access(
      suppressMessages(whep:::.add_historical_yields(mk_r(hy_df), hy_iy))
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      suppressMessages(whep:::.add_historical_yields(hy_df, mk_r_dt(hy_iy)))
    ),
    "restricted"
  )
})

test_that("caller DT immutability and edge diagnostics hold", {
  # 1. .bp_gforce_collapse must not mutate caller data.table
  dt_gf <- data.table::data.table(
    year = c(2010L, 2010L),
    k = c("a", "a"),
    v = c(10, 20),
    s = c("FAOSTAT_prod", NA_character_),
    fl = c("A", "A")
  )
  gf_cols <- c("year", "k", "v", "s", "fl")
  gf_res <- whep:::.bp_gforce_collapse(
    dt_gf,
    by_cols = c("year", "k"),
    num_exprs = list(v = quote(sum(v, na.rm = TRUE))),
    char_cols = "s",
    flag_cols = "fl"
  )
  expect_identical(names(dt_gf), gf_cols)
  expect_equal(gf_res$v, 30)

  # 2. .cross_join must not mutate caller data.tables x or y
  x_dt <- data.table::data.table(a = 1:2)
  y_dt <- data.table::data.table(b = c("u", "v"))
  cj <- whep:::.cross_join(x_dt, y_dt)
  expect_identical(names(x_dt), "a")
  expect_identical(names(y_dt), "b")
  expect_equal(nrow(cj), 4L)

  # 3. .same_source_collisions + .warn_same_source_dupes on NA survivor
  dup_dt <- data.table::data.table(
    year = c(2010L, 2010L),
    polity_code = c("ESP-1975-2025", "ESP-1975-2025"),
    item_prod_code = c("15", "15"),
    unit = c("tonnes", "tonnes"),
    source = c("FAOSTAT_prod", "FAOSTAT_prod"),
    value = c(NA_real_, 100)
  )
  by_c <- c("year", "polity_code", "item_prod_code", "unit")
  coll <- whep:::.same_source_collisions(dup_dt, by_c, .already_dup = TRUE)
  expect_equal(coll$dropped, 100)
  expect_warning(
    whep:::.warn_same_source_dupes(dup_dt, by_c, .already_dup = TRUE),
    "100 tonnes discarded"
  )
  expect_warning(
    whep:::.warn_same_source_dupes(dup_dt, by_c, .already_dup = TRUE),
    "carries more than one row"
  )

  # 4. .prepare_historical_production abort bullet carries x name
  err_cond <- tryCatch(
    whep:::.prepare_historical_production(
      tibble::tibble(year = 1950L, polity_code = "ESP-1940-1975"),
      years = 1950L
    ),
    error = function(e) e
  )
  expect_s3_class(err_cond, "error")
  expect_true("x" %in% names(err_cond$body))
  expect_true(any(grepl("Missing:", err_cond$body, fixed = TRUE)))
  expect_identical(
    names(err_cond$body)[grepl("Missing:", err_cond$body, fixed = TRUE)],
    "x"
  )

  # 5. .fodder_crop_liv emits zero warnings on 0-row or all-NA i_fodder
  fcl_stub <- tibble::tibble(year = 2010L, value = 1)
  fod_empty <- tibble::tibble(year = integer(0L))
  fod_na <- tibble::tibble(year = NA_integer_)
  expect_no_warning(whep:::.fodder_crop_liv(fcl_stub, fod_empty))
  expect_no_warning(whep:::.fodder_crop_liv(fcl_stub, fod_na))

  # 6. .read_cbs_production returns NA_real_ (not NaN) for all-NA value groups
  cbs_na <- testthat::with_mocked_bindings(
    .extract_cb = function(alias, years = NULL, elements = NULL) {
      if (alias == "faostat-fbs-new") {
        tibble::tibble(
          year = 2010L,
          area = "Spain",
          area_code = 203L,
          item_cbs = "Wheat and products",
          item_cbs_code = 2511L,
          element = "production",
          value = NA_real_
        )
      } else {
        tibble::tibble(
          year = integer(0L),
          area = character(0L),
          area_code = integer(0L),
          item_cbs = character(0L),
          item_cbs_code = integer(0L),
          element = character(0L),
          value = numeric(0L)
        )
      }
    },
    .package = "whep",
    code = suppressMessages(whep:::.read_cbs_production(years = 2010L))
  )
  expect_true(is.na(cbs_na$t_cbs))
  expect_false(is.nan(cbs_na$t_cbs))

  # 7. .compute_stock_shares drops non-finite shares when stocks cancel to 0
  st_cancel <- tibble::tibble(
    year = c(2010L, 2010L),
    polity_code = c("ESP-1975-2025", "ESP-1975-2025"),
    item_cbs_code = c(960, 961),
    value = c(100, -100)
  )
  sh_cancel <- whep:::.compute_stock_shares(fao_stocks = st_cancel)
  expect_equal(nrow(sh_cancel), 0L)
})

test_that(".prod_source_rank ranks LUH2_polity_* and LUH2_grassland_held cleanly (#2256)", {
  srcs <- c(
    "LUH2_polity_cropland",
    "LUH2_polity_agriland",
    "LUH2_grassland_held"
  )
  expect_identical(whep:::.prod_source_rank(srcs), c(9L, 10L, 11L))
  expect_identical(
    whep:::.prod_source_rank(paste0(srcs, ":yield_spike_replaced")),
    c(9L, 10L, 11L)
  )
  expect_true(all(
    whep:::.prod_source_rank(srcs) < whep:::.prod_source_rank("Estimated")
  ))
  expect_identical(
    whep:::.best_prod_source(c("LUH2_grassland_held", "LUH2_grassland")),
    "LUH2_grassland"
  )

  dd_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value, ~source,
    1900L, "ESP-1800-2025", "15",            "tonnes", 100,    "Estimated",
    1900L, "ESP-1800-2025", "15",            "tonnes", 120,    "LUH2_polity_cropland",
    1900L, "ESP-1800-2025", "866",           "tonnes", 50,     "Estimated",
    1900L, "ESP-1800-2025", "866",           "tonnes", 60,     "LUH2_polity_agriland",
    2023L, "ESP-1800-2025", "3001",          "ha",     80,     "Estimated",
    2023L, "ESP-1800-2025", "3001",          "ha",     90,     "LUH2_grassland_held"
  )
  dd_out <- whep:::.dedup_production(dd_in)
  expect_equal(
    dd_out$source[match(c("15", "866", "3001"), dd_out$item_prod_code)],
    c("LUH2_polity_cropland", "LUH2_polity_agriland", "LUH2_grassland_held")
  )

  # Paddy-to-milled rice conversion applies identically to LUH2_polity_* (#2256)
  rice_df <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit,    ~value, ~source,
    1900L, "ESP-1800-2025", "27",            2807L,          "tonnes", 100,    "LUH2_cropland",
    1901L, "ESP-1800-2025", "27",            2807L,          "tonnes", 100,    "LUH2_polity_cropland",
    1902L, "ESP-1800-2025", "27",            2807L,          "tonnes", 100,    "LUH2_polity_agriland"
  )
  rice_out <- whep:::.fix_rice_milled_equiv(rice_df)
  rate <- whep:::.rice_milled_extraction_rate()
  expect_equal(rice_out$value, rep(100 * rate, 3L))
})

test_that(".carry_forward_shares renormalizes shares on asymmetric sub-item dropout (#2255)", {
  sh <- tibble::tribble(
    ~year, ~polity_code,    ~Item_Code, ~item_cbs_code, ~share,
    2010L, "ESP-1975-2025", 866,        960,            0.3,
    2010L, "ESP-1975-2025", 866,        961,            0.7,
    2011L, "ESP-1975-2025", 866,        960,            1.0
  )
  res <- whep:::.carry_forward_shares(sh, 2010L:2012L)
  sums <- dplyr::summarise(
    res,
    sum_share = sum(.data$share),
    .by = c("year", "polity_code", "Item_Code")
  )
  expect_equal(sums$sum_share, rep(1, 3L), tolerance = 1e-12)

  # Year 2010 already summed to 1 and stays bit-identical.
  y10 <- dplyr::arrange(
    dplyr::filter(res, .data$year == 2010L),
    .data$item_cbs_code
  )
  expect_identical(y10$share, c(0.3, 0.7))

  # Years 2011-2012 renormalize (1.0, 0.7) / 1.7.
  y11 <- dplyr::arrange(
    dplyr::filter(res, .data$year == 2011L),
    .data$item_cbs_code
  )
  expect_equal(y11$share, c(1.0, 0.7) / 1.7, tolerance = 1e-12)

  # Zero-total groups must not divide by zero into NaN.
  sh_zero <- tibble::tribble(
    ~year, ~polity_code,    ~Item_Code, ~item_cbs_code, ~share,
    2010L, "ESP-1975-2025", 866,        960,            0,
    2010L, "ESP-1975-2025", 866,        961,            0
  )
  res_zero <- whep:::.carry_forward_shares(sh_zero, 2010L:2011L)
  expect_true(all(res_zero$share == 0 & is.finite(res_zero$share)))

  # End-to-end slaughter conservation under asymmetric stock dropout.
  stocks_drop <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~value,
    2010L, "ESP-1975-2025", 960L,           300,
    2010L, "ESP-1975-2025", 961L,           700,
    2011L, "ESP-1975-2025", 960L,           400
  )
  slaughter <- tibble::tribble(
    ~year, ~area,   ~polity_code,    ~item_cbs_code, ~value,
    2011L, "Spain", "ESP-1975-2025", 960L,           3000
  )
  split_out <- whep:::.split_slaughter_by_shares(
    slaughter,
    fao_stocks = stocks_drop
  )
  expect_equal(sum(split_out$value), 3000, tolerance = 1e-9)
})

test_that(".historical_land_wide re-anchors pin polities without area_code (#748)", {
  # Mimics the published historical-land-areas pin schema (no area_code column):
  # native historical polity codes such as ETH-1800-1889 and REU-1816-1946 must
  # re-anchor onto the 1961 anchor polities so .extend_historical() joins them.
  pin_like <- tibble::tribble(
    ~year, ~polity_code,       ~Cropland, ~Pasture, ~agriland,
    1850L, "ETH-1800-1889",    2,         3,        5,
    1850L, "REU-1816-1946",    1,         1,        2,
    1850L, "DZA-1831-1886",    4,         6,        10,
    1945L, "ETH-1941-1952",    5,         5,        10,
    1945L, "REU-1816-1946",    5,         5,        10,
    1945L, "DZA-1919-1962",    5,         5,        10,
    1946L, "ETH-1941-1952",    5,         5,        10,
    1946L, "REU-1946-2025",    10,        10,       20,
    1946L, "DZA-1919-1962",    10,        10,       20,
    1961L, "ETH-1952-1993",    10,        10,       20,
    1961L, "REU-1946-2025",    10,        10,       20,
    1961L, "DZA-1919-1962",    10,        10,       20,
    1961L, "PAK-1949-1971",    8,         4,        12,
    1961L, "PAK-WP-1949-1971", 6,         3,        9
  )

  testthat::local_mocked_bindings(
    .read_input = function(...) pin_like,
    .package = "whep"
  )

  lw <- expect_no_warning(
    whep:::.historical_land_wide(
      "historical_polity",
      c(1850L, 1945L, 1946L, 1961L)
    )
  )

  expect_identical(
    lw$polity_code[lw$year == 1850L],
    c("ETH-1952-1993", "REU-1946-2025", "DZA-1919-1962")
  )
  expect_identical(
    lw$polity_code[lw$year == 1945L],
    c("ETH-1952-1993", "REU-1946-2025", "DZA-1919-1962")
  )
  # Direct crosswalk polity PAK-WP-1949-1971 is preserved without duplicating.
  expect_equal(anyDuplicated(lw[, c("year", "polity_code")]), 0L)
  expect_equal(
    lw$Cropland[lw$year == 1961L & lw$polity_code == "PAK-WP-1949-1971"],
    6
  )

  # End-to-end pre-1962 backcast join across a historical polity boundary.
  yrs <- 1945L:1961L
  pin_cont <- dplyr::bind_rows(
    tibble::tibble(
      year = yrs,
      polity_code = ifelse(yrs < 1946L, "REU-1816-1946", "REU-1946-2025"),
      Cropland = ifelse(yrs < 1946L, 5, 10),
      Pasture = 0,
      agriland = ifelse(yrs < 1946L, 5, 10)
    ),
    tibble::tibble(
      year = yrs,
      polity_code = ifelse(yrs < 1952L, "ETH-1941-1952", "ETH-1952-1993"),
      Cropland = ifelse(yrs < 1952L, 5, 10),
      Pasture = 0,
      agriland = ifelse(yrs < 1952L, 5, 10)
    )
  )
  lw_cont <- testthat::with_mocked_bindings(
    whep:::.historical_land_wide("historical_polity", yrs),
    .read_input = function(...) pin_cont,
    .package = "whep"
  )
  primary_1961 <- tibble::tribble(
    ~year, ~polity_code,    ~area,          ~item_prod, ~item_prod_code,
    ~item_cbs,            ~item_cbs_code, ~live_anim,    ~live_anim_code,
    ~unit, ~value, ~source,
    1961L, "REU-1946-2025", "Reunion",      "Wheat",    15L,
    "Wheat and products", 2511L,          NA_character_, NA_integer_,
    "ha",  1000,            "FAOSTAT_prod",
    1961L, "ETH-1952-1993", "Ethiopia PDR", "Wheat",    15L,
    "Wheat and products", 2511L,          NA_character_, NA_integer_,
    "ha",  2000,            "FAOSTAT_prod"
  )
  dummy_land <- tibble::tibble(
    year = yrs,
    polity_code = "ESP-1800-2025",
    iso3c = "ESP",
    area = "Spain",
    Land_Use = "c3ann",
    Area_Mha = 1
  )
  ext <- expect_no_warning(
    whep:::.extend_historical(
      primary_raw2 = primary_1961,
      years_df = tibble::tibble(year = yrs),
      land_areas = dummy_land,
      federation_land = "none",
      land_wide = lw_cont,
      backcast_method = "legacy"
    )
  )
  reu_45 <- dplyr::filter(
    ext,
    .data$polity_code == "REU-1946-2025",
    .data$year == 1945L
  )
  eth_45 <- dplyr::filter(
    ext,
    .data$polity_code == "ETH-1952-1993",
    .data$year == 1945L
  )
  expect_equal(reu_45$value, 500, tolerance = 1e-9)
  expect_equal(eth_45$value, 1000, tolerance = 1e-9)
  expect_identical(
    c(reu_45$source, eth_45$source),
    c("LUH2_polity_cropland", "LUH2_polity_cropland")
  )
  # Edge cases: empty input and unknown/NA polity codes pass through unchanged.
  expect_identical(
    whep:::.reanchor_hist_land_polity(character(0L), integer(0L)),
    character(0L)
  )
  expect_identical(
    whep:::.reanchor_hist_land_polity(
      c("ZZZ-1234-5678", NA_character_),
      c(1850L, 1850L)
    ),
    c("ZZZ-1234-5678", NA_character_)
  )
})
