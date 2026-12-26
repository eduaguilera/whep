# build_n_loss_drivers(): the IPCC 2019 wet/dry drivers of the nitrogen loss
# cascade on the balance grid key. Offline: every layer comes from
# helper_n_loss_drivers.R through `data`.

.nld_build <- function(rows = .nld_rows(), window = "annual", ...) {
  suppressMessages(whep::build_n_loss_drivers(
    rows,
    window = window,
    data = .nld_inputs(2010L),
    ...
  ))
}

.nld_row <- function(tbl, lon, item, regime) {
  tbl[
    tbl$lon == lon &
      tbl$item_cbs_code %in% item &
      tbl$water_regime == regime,
  ]
}

testthat::test_that("the builder emits both driver tables with every column", {
  testthat::skip_if_not_installed("pointblank")
  out <- .nld_build()
  testthat::expect_named(
    out,
    c("n_balance_drivers", "n_balance_leaching_drivers")
  )
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year", "water_regime")
  out$n_balance_drivers |>
    pointblank::expect_col_exists(dplyr::all_of(c(
      key,
      "fert_type",
      "moisture_regime",
      "method_moisture_regime",
      "climate_fill_km",
      "climate",
      "method_climate",
      "irrig_type"
    )))
  out$n_balance_leaching_drivers |>
    pointblank::expect_col_exists(dplyr::all_of(c(
      key,
      "moisture_regime",
      "method_moisture_regime",
      "climate_fill_km"
    )))
  # One leaching row per balance key, one loss row per key and loss fert_type.
  rows <- .nld_rows()
  testthat::expect_identical(nrow(out$n_balance_leaching_drivers), nrow(rows))
  testthat::expect_identical(
    anyDuplicated(out$n_balance_leaching_drivers[key]),
    0L
  )
  testthat::expect_identical(nrow(out$n_balance_drivers), nrow(rows) * 7L)
  testthat::expect_setequal(
    unique(out$n_balance_drivers$fert_type),
    c("Excreta", "Liquid", "Solid", "SOM", "Synthetic", "Human", "Recycling")
  )
  for (tbl in out) {
    tbl |>
      pointblank::expect_col_vals_in_set("moisture_regime", c("wet", "dry"))
    tbl |> pointblank::expect_col_vals_not_null("method_moisture_regime")
  }
  out$n_balance_drivers |>
    pointblank::expect_col_vals_in_set("climate", c("ATL", "MED")) |>
    pointblank::expect_col_vals_in_set(
      "method_climate",
      "from_moisture_regime"
    ) |>
    pointblank::expect_col_vals_in_set(
      "irrig_type",
      c("Tier_1", "Flooded", "Med_average", "Rainfed")
    )
})

testthat::test_that("a fert_type column in the rows sets the loss rows", {
  rows <- dplyr::bind_rows(
    dplyr::mutate(.nld_rows()[1:2, ], fert_type = "Synthetic"),
    dplyr::mutate(.nld_rows()[3, ], fert_type = NA_character_)
  )
  out <- .nld_build(rows)
  testthat::expect_identical(nrow(out$n_balance_drivers), 2L)
  testthat::expect_true(all(out$n_balance_drivers$fert_type == "Synthetic"))
  # The row without a fert_type is a balance row only: it gets a leaching
  # driver and no loss driver.
  testthat::expect_identical(nrow(out$n_balance_leaching_drivers), 3L)
})

testthat::test_that("crop rows take the class build_cell_moisture_regime gives", {
  out <- .nld_build()$n_balance_leaching_drivers
  classes <- suppressMessages(whep::build_cell_moisture_regime(
    2010L,
    window = "annual",
    data = .nld_inputs(2010L)
  ))
  for (regime in c("irrigated", "rainfed")) {
    own <- .nld_row(out, 9.25, 2514L, regime)
    ref <- .nld_row(classes, 9.25, 2514L, regime)
    testthat::expect_identical(own$moisture_regime, ref$moisture_regime)
    testthat::expect_identical(
      own$method_moisture_regime,
      ref$method_moisture_regime
    )
  }
  # A's irrigated maize: 600 mm over 1000 mm of PET, dry.
  irrigated <- .nld_row(out, 9.25, 2514L, "irrigated")
  testthat::expect_identical(irrigated$moisture_regime, "dry")
  testthat::expect_identical(
    irrigated$method_moisture_regime,
    "ipcc2019_wet_dry;annual;precip"
  )
  testthat::expect_true(is.na(irrigated$climate_fill_km))
})

# Issue #1531: irrigated land in a cell dry on precipitation stays on the
# dry factors by default (IPCC 2019 Vol 4 Ch 11 Table 11.1 footnote 4, p.
# 11.13), and on the Mediterranean irrigated drivers; 500 mm of irrigation
# would otherwise lift A's maize to 1100 mm over 1000 mm of PET, wet.
testthat::test_that("irrigation does not move a dry row to wet by default", {
  inputs <- .nld_inputs(2010L)
  inputs$crop_depth$irrig_mm_irrigated[inputs$crop_depth$lon == 9.25] <- 500
  build <- function(...) {
    suppressMessages(whep::build_n_loss_drivers(
      .nld_rows(),
      window = "annual",
      data = inputs,
      ...
    ))
  }
  default <- build()$n_balance_drivers |>
    .nld_row(9.25, 2514L, "irrigated") |>
    dplyr::distinct(
      .data$moisture_regime,
      .data$climate,
      .data$irrig_type,
      .data$method_moisture_regime
    )
  testthat::expect_identical(default$moisture_regime, "dry")
  testthat::expect_identical(default$climate, "MED")
  testthat::expect_identical(default$irrig_type, "Med_average")
  testthat::expect_identical(
    default$method_moisture_regime,
    "ipcc2019_wet_dry;annual;precip"
  )
  with_irrig <- build(water = "precip_irrig")$n_balance_leaching_drivers |>
    .nld_row(9.25, 2514L, "irrigated")
  testthat::expect_identical(with_irrig$moisture_regime, "wet")
})

testthat::test_that("rows without a crop take the cell's rainfed class", {
  out <- .nld_build()$n_balance_leaching_drivers
  # No crop item (the SOM sequestration rows), in both water regimes: the
  # cell's precipitation-only class, since no crop means no irrigation.
  no_item <- out[is.na(out$item_cbs_code), ]
  testthat::expect_identical(nrow(no_item), 2L)
  testthat::expect_true(all(no_item$moisture_regime == "dry"))
  testthat::expect_true(all(
    no_item$method_moisture_regime ==
      "ipcc2019_wet_dry;annual;precip;cell_rainfed_class=no_crop_item"
  ))
  # An item WHEP has no regime land of (grass in B): the same cell class.
  grass <- .nld_row(out, 9.75, 3000L, "rainfed")
  testthat::expect_identical(grass$moisture_regime, "wet")
  testthat::expect_identical(
    grass$method_moisture_regime,
    "ipcc2019_wet_dry;annual;precip;cell_rainfed_class=no_regime_area"
  )
})

testthat::test_that("irrigated rows without N keep their cell's class", {
  out <- .nld_build()$n_balance_leaching_drivers
  rice <- out[out$item_cbs_code %in% 2807L & out$water_regime == "irrigated", ]
  testthat::expect_identical(nrow(rice), 2L)
  testthat::expect_true(all(stringr::str_detect(
    rice$method_moisture_regime,
    "cell_rainfed_class=no_regime_area"
  )))
})

testthat::test_that("an irrigated row with N cannot take its cell's class", {
  # Irrigated N on rice, an item WHEP holds no irrigated land of in A or B:
  # the balance and the moisture regime disagree on the item's regime land,
  # so the precipitation-only class would price irrigated N as rainfed.
  rows <- .nld_rows()
  wet_rice <- rows$item_cbs_code %in% 2807L & rows$water_regime == "irrigated"
  rows$n_input_t[wet_rice] <- c(5, 2)
  err <- testthat::expect_error(
    .nld_build(rows),
    class = "whep_n_loss_drivers_irrigated_cell_class"
  )
  msg <- cli::ansi_strip(conditionMessage(err))
  testthat::expect_match(msg, "2 irrigated balance rows", fixed = TRUE)
  testthat::expect_match(msg, "2807: 7 t N", fixed = TRUE)
})

testthat::test_that("irrigated rows without an N column are refused", {
  # Without N, an irrigated row taking its cell's class cannot be shown to
  # carry none: an absent column is not a column of zeros.
  rows <- dplyr::select(.nld_rows(), -"n_input_t")
  err <- testthat::expect_error(
    .nld_build(rows),
    class = "whep_n_loss_drivers_irrigated_cell_class"
  )
  testthat::expect_match(
    cli::ansi_strip(conditionMessage(err)),
    "3 irrigated balance rows",
    fixed = TRUE
  )
})

testthat::test_that("a cell without CRU climate takes its nearest CRU cell's", {
  testthat::expect_message(
    out <- whep::build_n_loss_drivers(
      .nld_rows(),
      window = "annual",
      data = .nld_inputs(2010L)
    ),
    class = "whep_moisture_regime_nearest_climate"
  )
  c_row <- .nld_row(out$n_balance_leaching_drivers, 10.25, 2514L, "rainfed")
  # C's nearest CRU land cell is B (wet), not A (dry).
  testthat::expect_identical(c_row$moisture_regime, "wet")
  testthat::expect_equal(
    c_row$climate_fill_km,
    .nld_km(10.25, 47.75, 9.75, 47.75),
    tolerance = 1e-9
  )
  testthat::expect_identical(
    c_row$method_moisture_regime,
    paste0(
      "ipcc2019_wet_dry;annual;precip;",
      "nearest_cru_cell=mat_c+frost_days+prec_mm+pet_mm"
    )
  )
  # Rows in cells CRU covers keep their own climate and no distance.
  own <- out$n_balance_leaching_drivers[
    out$n_balance_leaching_drivers$lon != 10.25,
  ]
  testthat::expect_true(all(is.na(own$climate_fill_km)))
  testthat::expect_false(any(stringr::str_detect(
    own$method_moisture_regime,
    "nearest_cru_cell"
  )))
  # Nothing is left without a class.
  testthat::expect_false(anyNA(out$n_balance_leaching_drivers$moisture_regime))
  testthat::expect_false(anyNA(out$n_balance_drivers$moisture_regime))
})

testthat::test_that("the ATL/MED drivers follow the wet/dry class, rice flooded", {
  out <- .nld_build()$n_balance_drivers |>
    dplyr::filter(.data$fert_type == "Synthetic")
  get <- function(lon, item, regime, col) {
    .nld_row(out, lon, item, regime)[[col]]
  }
  # Dry A -> MED; wet B and C (filled from B) -> ATL.
  testthat::expect_identical(get(9.25, 2514L, "irrigated", "climate"), "MED")
  testthat::expect_identical(get(9.75, 3000L, "rainfed", "climate"), "ATL")
  testthat::expect_identical(get(10.25, 2514L, "rainfed", "climate"), "ATL")
  # MED irrigated -> Med_average, MED rainfed -> Rainfed, other ATL -> Tier_1.
  testthat::expect_identical(
    get(9.25, 2514L, "irrigated", "irrig_type"),
    "Med_average"
  )
  testthat::expect_identical(
    get(9.25, 2514L, "rainfed", "irrig_type"),
    "Rainfed"
  )
  testthat::expect_identical(
    get(9.75, 3000L, "rainfed", "irrig_type"),
    "Tier_1"
  )
  # Rice (2807) is Flooded in both climates and both water regimes.
  rice <- out[out$item_cbs_code %in% 2807L, ]
  testthat::expect_identical(nrow(rice), 4L)
  testthat::expect_setequal(rice$climate, c("ATL", "MED"))
  testthat::expect_setequal(rice$water_regime, c("irrigated", "rainfed"))
  testthat::expect_true(all(rice$irrig_type == "Flooded"))
  # Every combination the ATL/MED options read has a factor in both tables.
  combos <- dplyr::distinct(out, .data$irrig_type, .data$climate)
  testthat::expect_false(anyNA(
    dplyr::left_join(
      combos,
      whep::n2o_efs_disaggregated,
      by = c("irrig_type", "climate")
    )$ef
  ))
  testthat::expect_false(anyNA(
    dplyr::left_join(
      combos,
      whep::n2o_efs_ipcc2006,
      by = c("irrig_type", "climate")
    )$ef
  ))
})

testthat::test_that("the trailing 30-year default runs on a full window", {
  out <- suppressMessages(whep::build_n_loss_drivers(
    .nld_rows(),
    data = .nld_inputs(1981:2010)
  ))
  irrigated <- .nld_row(
    out$n_balance_leaching_drivers,
    9.25,
    2514L,
    "irrigated"
  )
  testthat::expect_identical(
    irrigated$method_moisture_regime,
    "ipcc2019_wet_dry;trailing_30;precip"
  )
  testthat::expect_false(anyNA(out$n_balance_leaching_drivers$moisture_regime))
})

testthat::test_that("a row the classifier cannot class aborts", {
  # No regime areas for 1985: whether A's maize was irrigated that year is
  # unknown, so its irrigated row's 30-year water term (with irrigation) is
  # missing.
  data <- .nld_inputs(1981:2010)
  data$regime_areas <- data$regime_areas[data$regime_areas$year != 1985L, ]
  err <- testthat::expect_error(
    suppressMessages(whep::build_n_loss_drivers(
      .nld_rows(),
      water = "precip_irrig",
      data = data
    )),
    class = "whep_n_loss_drivers_unclassified"
  )
  msg <- cli::ansi_strip(conditionMessage(err))
  testthat::expect_match(msg, "missing=irrig_mm", fixed = TRUE)
  testthat::expect_match(msg, "1 balance row", fixed = TRUE)
})

testthat::test_that("the rows are checked", {
  rows <- .nld_rows()
  testthat::expect_error(
    whep::build_n_loss_drivers(),
    class = "whep_n_loss_drivers_rows"
  )
  testthat::expect_error(
    whep::build_n_loss_drivers(dplyr::select(rows, -"water_regime")),
    class = "whep_n_loss_drivers_rows"
  )
  bad <- rows
  bad$water_regime[1] <- "flooded"
  testthat::expect_error(
    whep::build_n_loss_drivers(bad),
    class = "whep_n_loss_drivers_rows"
  )
  testthat::expect_error(
    whep::build_n_loss_drivers(rows[0, ]),
    class = "whep_n_loss_drivers_rows"
  )
})

testthat::test_that("an absent precipitation layer aborts though every row classes", {
  # A layer of zeros classes every row (all dry, ratio 0 < 1), so a check
  # that each row got a class is satisfied by the vacuous input.
  data <- .nld_inputs(2010L)
  data$climate$annual_precip_mm <- 0
  vacuous <- whep:::.cmr_rename_climate(data$climate)
  classes <- whep:::.apply_wet_dry(vacuous, "precip")
  expect_supplied_guard(
    identity = !anyNA(classes$moisture_regime) &&
      nrow(classes) == nrow(vacuous),
    guard = whep::build_n_loss_drivers(
      .nld_rows(),
      window = "annual",
      data = data
    )
  )
})

testthat::test_that("the example returns both tables with the built columns", {
  example <- whep::build_n_loss_drivers(example = TRUE)
  rows_pol <- .nld_rows() |>
    dplyr::mutate(polity_code = "DEU-1990-2025") |>
    dplyr::select(-"area_code")
  data_pol <- .nld_inputs(2010L)
  data_pol$regime_areas <- data_pol$regime_areas |>
    dplyr::mutate(polity_code = "DEU-1990-2025") |>
    dplyr::select(-"area_code")
  built <- suppressMessages(whep::build_n_loss_drivers(
    rows_pol,
    window = "annual",
    data = data_pol
  ))
  testthat::expect_named(example, names(built))
  for (nm in names(built)) {
    testthat::expect_setequal(names(example[[nm]]), names(built[[nm]]))
    testthat::expect_gt(nrow(example[[nm]]), 0L)
  }
})

testthat::test_that("build_n_loss_drivers runs on pure polity_code with parity", {
  rows_area <- .nld_rows()
  rows_pol <- rows_area |>
    dplyr::mutate(polity_code = "DEU-1990-2025") |>
    dplyr::select(-"area_code")
  testthat::expect_false("area_code" %in% names(rows_pol))

  ref <- .nld_build(rows_area)
  classes_area <- suppressMessages(whep::build_cell_moisture_regime(
    2010L,
    window = "annual",
    data = .nld_inputs(2010L)
  ))
  classes_pol <- classes_area |>
    dplyr::mutate(polity_code = "DEU-1990-2025") |>
    dplyr::select(-"area_code", -dplyr::any_of("reporting_polity_code"))

  data_pol <- .nld_inputs(2010L)
  data_pol$moisture_regime <- classes_pol
  data_pol$regime_areas <- data_pol$regime_areas |>
    dplyr::mutate(polity_code = "DEU-1990-2025") |>
    dplyr::select(-"area_code")
  out_pol <- suppressMessages(whep::build_n_loss_drivers(
    rows_pol,
    window = "annual",
    data = data_pol
  ))

  for (nm in c("n_balance_drivers", "n_balance_leaching_drivers")) {
    testthat::expect_true("polity_code" %in% names(out_pol[[nm]]))
    testthat::expect_false("area_code" %in% names(out_pol[[nm]]))
    testthat::expect_identical(nrow(out_pol[[nm]]), nrow(ref[[nm]]))
    testthat::expect_identical(
      out_pol[[nm]]$moisture_regime,
      ref[[nm]]$moisture_regime
    )
    testthat::expect_identical(
      out_pol[[nm]]$method_moisture_regime,
      ref[[nm]]$method_moisture_regime
    )
  }
  testthat::expect_identical(
    out_pol$n_balance_drivers$climate,
    ref$n_balance_drivers$climate
  )
  testthat::expect_identical(
    out_pol$n_balance_drivers$irrig_type,
    ref$n_balance_drivers$irrig_type
  )

  # Legacy area_code moisture_regime resolves via Boundary-1 .ensure_polity_key.
  data_mixed <- .nld_inputs(2010L)
  data_mixed$moisture_regime <- dplyr::select(
    classes_area,
    -dplyr::any_of(c("polity_code", "reporting_polity_code"))
  )
  out_mixed <- suppressMessages(whep::build_n_loss_drivers(
    rows_pol,
    window = "annual",
    data = data_mixed
  ))
  testthat::expect_identical(
    out_mixed$n_balance_leaching_drivers$moisture_regime,
    ref$n_balance_leaching_drivers$moisture_regime
  )
})

testthat::test_that("dry_climate defaults to MED and opt-in NA leaves dry rows unmapped", {
  # whep#1533: default maps wet to ATL and dry to MED bit-for-bit; opt-in
  # dry_climate = "NA" leaves dry rows unmapped so Mediterranean-calibrated
  # factors are not silently applied to non-Mediterranean dry climates.
  default <- .nld_build()
  explicit <- .nld_build(methods = list(dry_climate = "MED"))
  testthat::expect_identical(default, explicit)

  unmapped <- .nld_build(methods = list(dry_climate = "NA"))
  testthat::expect_identical(
    unmapped$n_balance_drivers$moisture_regime,
    default$n_balance_drivers$moisture_regime
  )
  testthat::expect_identical(
    unmapped$n_balance_drivers$method_moisture_regime,
    default$n_balance_drivers$method_moisture_regime
  )
  testthat::expect_identical(
    unmapped$n_balance_leaching_drivers,
    default$n_balance_leaching_drivers
  )

  drv <- unmapped$n_balance_drivers
  wet <- drv$moisture_regime == "wet"
  dry <- drv$moisture_regime == "dry"
  testthat::expect_true(any(wet) && any(dry))

  # Wet rows stay ATL / from_moisture_regime with identical irrig_type.
  testthat::expect_identical(drv[wet, ], default$n_balance_drivers[wet, ])
  # Dry rows leave climate and irrig_type NA and stamp dry_unmapped.
  testthat::expect_true(all(is.na(drv$climate[dry])))
  testthat::expect_true(all(is.na(drv$irrig_type[dry])))
  testthat::expect_true(all(
    drv$method_climate[dry] == "from_moisture_regime;dry_unmapped"
  ))

  # Downstream effect: IPCC 2019 wet/dry is unaffected, while ATL/MED methods
  # abort on the unmapped dry rows rather than extrapolating MED modifiers.
  sample_rows <- drv |>
    dplyr::filter(
      .data$fert_type == "Synthetic",
      !is.na(.data$item_cbs_code)
    ) |>
    dplyr::mutate(n_input_t = 10)
  ipcc_out <- whep::calculate_soil_n2o(sample_rows, method = "ipcc2019")
  testthat::expect_false(anyNA(ipcc_out$n2o_direct_n_t))
  testthat::expect_error(
    whep::calculate_soil_n2o(sample_rows, method = "aguilera")
  )
  testthat::expect_error(
    whep::calculate_soil_n2o(sample_rows, method = "ipcc2019_atl_med")
  )
})

testthat::test_that("dry_climate rejects invalid values", {
  testthat::expect_identical(
    whep:::.nld_methods(list())$dry_climate,
    "MED"
  )
  testthat::expect_identical(
    whep:::.nld_methods(list(dry_climate = "NA"))$dry_climate,
    "NA"
  )
  testthat::expect_error(
    .nld_build(methods = list(dry_climate = "ATL")),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.nld_methods(list(dry_climate = NA_character_)),
    class = "rlang_error"
  )
})

testthat::test_that("build_n_loss_drivers carries restricted access on both tables and avoids .internal.selfref leaks", {
  rows_r <- whep::whep_carry_access(
    dplyr::mutate(.nld_rows(), data_access = "restricted")
  )
  out_expand <- .nld_build(rows_r)
  for (tbl in out_expand) {
    testthat::expect_true(inherits(tbl, "whep_restricted_tbl"))
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
    testthat::expect_null(attr(tbl, ".internal.selfref"))
  }

  rows_ft <- dplyr::mutate(rows_r, fert_type = "Synthetic")
  out_ft <- .nld_build(rows_ft)
  testthat::expect_identical(nrow(out_ft$n_balance_drivers), nrow(.nld_rows()))
  testthat::expect_true(inherits(
    out_ft$n_balance_drivers,
    "whep_restricted_tbl"
  ))
  testthat::expect_null(attr(out_ft$n_balance_drivers, ".internal.selfref"))
})

# Offline invariants, monotonicity, edge cases, and mocked readers -------------

testthat::test_that("moisture classification is monotonic in precipitation and PET, with non-negative fill distance", {
  # Sweeping precipitation upward at fixed PET = 1000 mm must transition dry ->
  # wet monotonically (never reversing wet -> dry).
  row_one <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~water_regime, ~n_input_t,
    9.25, 47.75, "DEU-1990-2025", 2514L,          2010L, "rainfed",     3
  )
  precip_grid <- c(200, 600, 999, 1001, 1500)
  cls_by_p <- vapply(
    precip_grid,
    \(p) {
      inp <- .nld_inputs(2010L)
      inp$climate$annual_precip_mm <- p
      inp$regime_areas <- inp$regime_areas |>
        dplyr::mutate(polity_code = "DEU-1990-2025") |>
        dplyr::select(-"area_code")
      out <- suppressMessages(whep::build_n_loss_drivers(
        row_one,
        window = "annual",
        data = inp
      ))
      out$n_balance_leaching_drivers$moisture_regime
    },
    character(1L)
  )
  wet_flag_p <- as.integer(cls_by_p == "wet")
  testthat::expect_true(all(diff(wet_flag_p) >= 0L))
  testthat::expect_identical(cls_by_p[[1L]], "dry")
  testthat::expect_identical(cls_by_p[[length(cls_by_p)]], "wet")

  # Sweeping PET upward at fixed precipitation = 1000 mm transitions wet -> dry.
  pet_grid <- c(500, 999, 1001, 1500)
  cls_by_pet <- vapply(
    pet_grid,
    \(pet) {
      inp <- .nld_inputs(2010L)
      inp$climate$annual_precip_mm <- 1000
      inp$climate$annual_pet_mm <- pet
      inp$regime_areas <- inp$regime_areas |>
        dplyr::mutate(polity_code = "DEU-1990-2025") |>
        dplyr::select(-"area_code")
      out <- suppressMessages(whep::build_n_loss_drivers(
        row_one,
        window = "annual",
        data = inp
      ))
      out$n_balance_leaching_drivers$moisture_regime
    },
    character(1L)
  )
  wet_flag_pet <- as.integer(cls_by_pet == "wet")
  testthat::expect_true(all(diff(wet_flag_pet) <= 0L))
  testthat::expect_identical(cls_by_pet[[1L]], "wet")
  testthat::expect_identical(cls_by_pet[[length(cls_by_pet)]], "dry")

  # Fill distance invariant: NA on covered cells, strictly positive finite km
  # on off-mask cells.
  out_all <- .nld_build()$n_balance_leaching_drivers
  filled <- !is.na(out_all$climate_fill_km)
  testthat::expect_true(any(filled) && any(!filled))
  testthat::expect_true(all(
    is.finite(out_all$climate_fill_km[filled]) &
      out_all$climate_fill_km[filled] > 0
  ))
})

testthat::test_that("build_n_loss_drivers is idempotent, order-invariant, and preserves caller coordinates", {
  rows <- .nld_rows()
  out1 <- .nld_build(rows)
  out2 <- .nld_build(rows)
  testthat::expect_identical(out1, out2)

  # Reversing row order yields identical per-key assignments.
  rev_rows <- rows[rev(seq_len(nrow(rows))), , drop = FALSE]
  out_rev <- .nld_build(rev_rows)
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year", "water_regime")
  ord_l1 <- dplyr::arrange(
    out1$n_balance_leaching_drivers,
    dplyr::across(dplyr::all_of(key))
  )
  ord_l2 <- dplyr::arrange(
    out_rev$n_balance_leaching_drivers,
    dplyr::across(dplyr::all_of(key))
  )
  testthat::expect_identical(ord_l1, ord_l2)

  ord_d1 <- dplyr::arrange(
    out1$n_balance_drivers,
    dplyr::across(dplyr::all_of(c(key, "fert_type")))
  )
  ord_d2 <- dplyr::arrange(
    out_rev$n_balance_drivers,
    dplyr::across(dplyr::all_of(c(key, "fert_type")))
  )
  testthat::expect_identical(ord_d1, ord_d2)

  # Duplicate input rows collapse to unique balance keys (and unique key +
  # fert_type pairs when fert_type is supplied).
  dup_rows <- dplyr::bind_rows(rows, rows[seq_len(3L), ])
  out_dup <- .nld_build(dup_rows)
  testthat::expect_identical(
    nrow(out_dup$n_balance_leaching_drivers),
    nrow(rows)
  )
  testthat::expect_identical(nrow(out_dup$n_balance_drivers), nrow(rows) * 7L)

  # Unrounded lon/lat still join rounded moisture classes and preserve exact
  # caller coordinates in both output tables.
  unrnd <- tibble::tribble(
    ~lon,    ~lat,    ~polity_code,    ~item_cbs_code, ~year, ~water_regime, ~n_input_t,
    9.25001, 47.75001, "DEU-1990-2025", 2514L,         2010L, "rainfed",     3,
    9.25002, 47.75002, "DEU-1990-2025", 2514L,         2010L, "rainfed",     4
  )
  inp_pol <- .nld_inputs(2010L)
  inp_pol$regime_areas <- inp_pol$regime_areas |>
    dplyr::mutate(polity_code = "DEU-1990-2025") |>
    dplyr::select(-"area_code")
  out_unrnd <- suppressMessages(whep::build_n_loss_drivers(
    unrnd,
    window = "annual",
    data = inp_pol
  ))
  testthat::expect_equal(
    out_unrnd$n_balance_leaching_drivers$lon,
    c(9.25001, 9.25002)
  )
  testthat::expect_true(all(
    out_unrnd$n_balance_leaching_drivers$moisture_regime == "dry"
  ))
})

testthat::test_that("normal window, fracleach_surplus, multi-year flip, and single-row inputs work offline", {
  # Normal 1991-2020 window stamps normal_1991_2020 cleanly
  out_norm <- suppressMessages(whep::build_n_loss_drivers(
    .nld_rows(),
    window = "normal",
    data = .nld_inputs(1991:2020)
  ))
  testthat::expect_true(all(stringr::str_detect(
    out_norm$n_balance_leaching_drivers$method_moisture_regime,
    "^ipcc2019_wet_dry;normal_1991_2020;precip"
  )))
  testthat::expect_false(anyNA(
    out_norm$n_balance_leaching_drivers$moisture_regime
  ))

  # fracleach_surplus emits identical leaching drivers to ipcc_fracleach
  out_ipcc <- .nld_build(methods = list(leaching = "ipcc_fracleach"))
  out_surp <- .nld_build(methods = list(leaching = "fracleach_surplus"))
  testthat::expect_identical(
    out_surp$n_balance_leaching_drivers,
    out_ipcc$n_balance_leaching_drivers
  )

  # Multi-year input where cell A flips dry (2009) -> wet (2010)
  inp_2y <- .nld_inputs(c(2009L, 2010L))
  inp_2y$climate$annual_precip_mm[
    inp_2y$climate$lon == 9.25 & inp_2y$climate$year == 2010L
  ] <- 1400
  rows_2y <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~item_cbs_code, ~year, ~water_regime, ~n_input_t,
    9.25, 47.75, 79L,        2514L,          2009L, "rainfed",     3,
    9.25, 47.75, 79L,        2514L,          2010L, "rainfed",     3
  )
  out_2y <- suppressMessages(whep::build_n_loss_drivers(
    rows_2y,
    window = "annual",
    data = inp_2y
  ))$n_balance_leaching_drivers
  testthat::expect_identical(
    out_2y$moisture_regime[order(out_2y$year)],
    c("dry", "wet")
  )

  # Single-row, single-year minimal call
  out_1 <- .nld_build(.nld_rows()[2L, ])
  testthat::expect_identical(nrow(out_1$n_balance_leaching_drivers), 1L)
  testthat::expect_identical(nrow(out_1$n_balance_drivers), 7L)
})

testthat::test_that("edge cases: all-NA fert_type, empty/minimal moisture_regime, duplicate N, and aborts", {
  # All fert_type = NA yields 0-row n_balance_drivers with full schema while
  # preserving all leaching driver rows
  rows_na_ft <- dplyr::mutate(.nld_rows(), fert_type = NA_character_)
  out_na_ft <- .nld_build(rows_na_ft)
  testthat::expect_identical(nrow(out_na_ft$n_balance_drivers), 0L)
  testthat::expect_true(all(
    c(
      "lon",
      "lat",
      "area_code",
      "item_cbs_code",
      "year",
      "water_regime",
      "fert_type",
      "moisture_regime",
      "climate",
      "irrig_type",
      "method_moisture_regime",
      "method_climate",
      "climate_fill_km"
    ) %in%
      names(out_na_ft$n_balance_drivers)
  ))
  testthat::expect_identical(
    nrow(out_na_ft$n_balance_leaching_drivers),
    nrow(.nld_rows())
  )

  # 0-row data$moisture_regime sends every rainfed / zero-N irrigated row to
  # its cell precipitation-only class with stamped reason
  classes <- suppressMessages(whep::build_cell_moisture_regime(
    2010L,
    window = "annual",
    data = .nld_inputs(2010L)
  ))
  inp_empty_mr <- .nld_inputs(2010L)
  inp_empty_mr$moisture_regime <- classes[0L, ]
  rainfed_only <- .nld_rows()[.nld_rows()$water_regime == "rainfed", ]
  out_empty_mr <- suppressMessages(whep::build_n_loss_drivers(
    rainfed_only,
    window = "annual",
    data = inp_empty_mr
  ))
  testthat::expect_true(all(stringr::str_detect(
    out_empty_mr$n_balance_leaching_drivers$method_moisture_regime,
    "cell_rainfed_class="
  )))

  # data$moisture_regime without optional climate_fill_km column still works
  inp_no_km <- .nld_inputs(2010L)
  inp_no_km$moisture_regime <- dplyr::select(classes, -"climate_fill_km")
  out_no_km <- suppressMessages(whep::build_n_loss_drivers(
    .nld_rows(),
    window = "annual",
    data = inp_no_km
  ))
  testthat::expect_identical(
    nrow(out_no_km$n_balance_leaching_drivers),
    nrow(.nld_rows())
  )

  # Duplicate keys in data$moisture_regime abort in many-to-one join
  inp_dup_mr <- .nld_inputs(2010L)
  inp_dup_mr$moisture_regime <- dplyr::bind_rows(classes, classes[1L, ])
  testthat::expect_error(
    suppressMessages(whep::build_n_loss_drivers(
      .nld_rows(),
      window = "annual",
      data = inp_dup_mr
    )),
    "Duplicate join keys"
  )

  # Duplicate irrigated key with mixed n_input_t: (0, 5) and (0, NA) abort;
  # (0, 0) succeeds; negative (-1) aborts
  irr_rice <- .nld_rows()[5L, ]
  testthat::expect_error(
    .nld_build(dplyr::bind_rows(
      irr_rice,
      dplyr::mutate(irr_rice, n_input_t = 5)
    )),
    class = "whep_n_loss_drivers_irrigated_cell_class"
  )
  testthat::expect_error(
    .nld_build(dplyr::bind_rows(
      irr_rice,
      dplyr::mutate(irr_rice, n_input_t = NA_real_)
    )),
    class = "whep_n_loss_drivers_irrigated_cell_class"
  )
  testthat::expect_error(
    .nld_build(dplyr::mutate(irr_rice, n_input_t = -1)),
    class = "whep_n_loss_drivers_irrigated_cell_class"
  )
  out_zero_dup <- .nld_build(dplyr::bind_rows(irr_rice, irr_rice))
  testthat::expect_identical(nrow(out_zero_dup$n_balance_leaching_drivers), 1L)

  # Validation aborts: non-df, NA/NaN coords, missing key cols, invalid args
  testthat::expect_error(
    whep::build_n_loss_drivers(list(lon = 9.25)),
    class = "whep_n_loss_drivers_rows"
  )
  testthat::expect_error(
    whep::build_n_loss_drivers(dplyr::mutate(.nld_rows()[1L, ], lat = NaN)),
    class = "whep_n_loss_drivers_rows"
  )
  testthat::expect_error(
    whep::build_n_loss_drivers(
      dplyr::mutate(.nld_rows()[1L, ], year = NA_integer_)
    ),
    class = "whep_n_loss_drivers_rows"
  )
  testthat::expect_error(
    whep::build_n_loss_drivers(dplyr::select(.nld_rows(), -"item_cbs_code")),
    class = "whep_n_loss_drivers_rows"
  )
  testthat::expect_error(
    .nld_build(window = "decadal"),
    class = "rlang_error"
  )
  testthat::expect_error(
    .nld_build(water = "groundwater"),
    class = "rlang_error"
  )
  testthat::expect_error(
    .nld_build(methods = list(unknown_opt = TRUE)),
    class = "whep_n_loss_drivers_methods"
  )
  testthat::expect_error(
    .nld_build(methods = list(leaching = "bad_method")),
    class = "rlang_error"
  )
})

testthat::test_that("build_n_loss_drivers works with mocked external climate/regime readers, data.table, and restricted data layers", {
  # Mocked external readers when data = NULL (no network, no files, no <<-)
  mock_env <- new.env(parent = emptyenv())
  mock_env$clim_calls <- 0L
  mock_env$cmr_calls <- 0L
  inp <- .nld_inputs(2010L)
  ref_classes <- suppressMessages(whep::build_cell_moisture_regime(
    2010L,
    window = "annual",
    data = inp
  ))
  ref_out <- .nld_build()
  clim_tbl <- whep:::.cmr_rename_climate(inp$climate)

  testthat::local_mocked_bindings(
    .cmr_read_cru = function(spec) {
      mock_env$clim_calls <- mock_env$clim_calls + 1L
      list(table = clim_tbl, record = sort(unique(clim_tbl$year)))
    },
    build_cell_moisture_regime = function(...) {
      mock_env$cmr_calls <- mock_env$cmr_calls + 1L
      ref_classes
    }
  )
  via_mock <- suppressMessages(whep::build_n_loss_drivers(
    .nld_rows(),
    window = "annual",
    data = NULL
  ))
  testthat::expect_identical(mock_env$clim_calls, 1L)
  testthat::expect_identical(mock_env$cmr_calls, 1L)
  testthat::expect_identical(via_mock, ref_out)

  # data.table rows (area_code) and data.table moisture_regime parity + no
  # .internal.selfref leak + immutability
  dt_rows <- data.table::as.data.table(.nld_rows())
  dt_mr <- data.table::as.data.table(ref_classes)
  orig_names <- names(dt_rows)
  inp_dt <- inp
  inp_dt$moisture_regime <- dt_mr
  out_dt <- suppressMessages(whep::build_n_loss_drivers(
    dt_rows,
    window = "annual",
    data = inp_dt
  ))
  testthat::expect_identical(out_dt, ref_out)
  testthat::expect_identical(names(dt_rows), orig_names)
  for (tbl in out_dt) {
    testthat::expect_s3_class(tbl, "tbl_df")
    testthat::expect_false(inherits(tbl, "data.table"))
    testthat::expect_null(attr(tbl, ".internal.selfref"))
  }

  # Restricted provenance propagates from data$climate and data$moisture_regime
  # (even without a data_access column) AND on 0-row all-NA fert_type drivers
  r_tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  inp_r_clim <- inp
  inp_r_clim$climate <- whep::whep_carry_access(inp$climate, r_tag)
  out_r_clim <- suppressMessages(whep::build_n_loss_drivers(
    .nld_rows(),
    window = "annual",
    data = inp_r_clim
  ))
  for (tbl in out_r_clim) {
    testthat::expect_identical(whep::whep_data_access(tbl), "restricted")
    testthat::expect_true(inherits(tbl, "whep_restricted_tbl"))
  }

  inp_r_mr <- inp
  inp_r_mr$moisture_regime <- whep::whep_carry_access(ref_classes, r_tag)
  out_r_mr <- suppressMessages(whep::build_n_loss_drivers(
    dplyr::mutate(.nld_rows(), fert_type = NA_character_),
    window = "annual",
    data = inp_r_mr
  ))
  testthat::expect_identical(nrow(out_r_mr$n_balance_drivers), 0L)
  testthat::expect_identical(
    whep::whep_data_access(out_r_mr$n_balance_drivers),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(out_r_mr$n_balance_leaching_drivers),
    "restricted"
  )

  # .nld_left_join direct edge cases: 0-row x, 0-row y, NA keys, restricted
  x_tbl <- tibble::tibble(k = c(1L, NA_integer_, 2L))
  y_tbl <- whep::whep_carry_access(
    tibble::tibble(k = c(1L, NA_integer_), v = c("a", "na_val")),
    r_tag
  )
  joined <- whep:::.nld_left_join(x_tbl, y_tbl, by = "k")
  testthat::expect_identical(joined$v, c("a", "na_val", NA_character_))
  testthat::expect_identical(whep::whep_data_access(joined), "restricted")

  j_empty_x <- whep:::.nld_left_join(x_tbl[0L, ], y_tbl, by = "k")
  testthat::expect_identical(nrow(j_empty_x), 0L)
  testthat::expect_identical(j_empty_x$v, character())
  testthat::expect_identical(whep::whep_data_access(j_empty_x), "restricted")

  j_empty_y <- whep:::.nld_left_join(x_tbl, y_tbl[0L, ], by = "k")
  testthat::expect_identical(j_empty_y$v, rep(NA_character_, 3L))
})

# Regression tests for mechanical bugs (W679 Bugs 5-7) -----------------------

testthat::test_that("build_n_loss_drivers and .nld_check_row_values accept native polity_code data.table", {
  pol_tbl <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~water_regime, ~n_input_t,
    9.25, 47.75, "DEU-1990-2025", 2514L,          2010L, "rainfed",     3,
    9.25, 47.75, "DEU-1990-2025", 2514L,          2010L, "irrigated",   2,
    9.75, 47.75, "DEU-1990-2025", NA_integer_,    2010L, "rainfed",     0
  )
  pol_dt <- data.table::as.data.table(pol_tbl)
  snap_names <- names(pol_dt)

  testthat::expect_no_error(whep:::.nld_check_row_values(pol_dt))

  inp <- .nld_inputs(2010L)
  inp$regime_areas <- inp$regime_areas |>
    dplyr::mutate(polity_code = "DEU-1990-2025") |>
    dplyr::select(-"area_code")
  out_tbl <- suppressMessages(whep::build_n_loss_drivers(
    pol_tbl,
    window = "annual",
    data = inp
  ))
  out_dt <- suppressMessages(whep::build_n_loss_drivers(
    pol_dt,
    window = "annual",
    data = inp
  ))
  testthat::expect_identical(out_dt, out_tbl)
  testthat::expect_identical(names(pol_dt), snap_names)
  for (tbl in out_dt) {
    testthat::expect_s3_class(tbl, "tbl_df")
    testthat::expect_false(inherits(tbl, "data.table"))
    testthat::expect_null(attr(tbl, ".internal.selfref"))
  }
})

testthat::test_that(".nld_check_row_values and build_n_loss_drivers reject Inf/-Inf coordinates and years", {
  base_row <- tibble::tibble(
    lon = 9.25,
    lat = 47.75,
    polity_code = "DEU-1990-2025",
    item_cbs_code = 2514L,
    year = 2010L,
    water_regime = "rainfed",
    n_input_t = 3
  )
  for (col in c("lon", "lat", "year")) {
    for (bad_v in c(Inf, -Inf)) {
      bad_row <- base_row
      bad_row[[col]] <- bad_v
      testthat::expect_error(
        whep:::.nld_check_row_values(bad_row),
        class = "whep_n_loss_drivers_rows"
      )
      testthat::expect_error(
        whep::build_n_loss_drivers(bad_row, window = "annual"),
        class = "whep_n_loss_drivers_rows"
      )
    }
  }
})

testthat::test_that(".nld_left_join handles data.table inputs without mutation or .internal.selfref", {
  x_tbl <- tibble::tibble(a = c(1L, 2L, 3L), keep = c("p", "q", "r"))
  y_tbl <- tibble::tibble(a = c(1L, 2L), b = c(10L, 11L))
  x_dt <- data.table::as.data.table(x_tbl)
  y_dt <- data.table::as.data.table(y_tbl)
  snap_x <- names(x_dt)
  snap_y <- names(y_dt)

  ref <- whep:::.nld_left_join(x_tbl, y_tbl, by = "a")
  res_both <- whep:::.nld_left_join(x_dt, y_dt, by = "a")
  res_x <- whep:::.nld_left_join(x_dt, y_tbl, by = "a")
  res_y <- whep:::.nld_left_join(x_tbl, y_dt, by = "a")

  testthat::expect_identical(res_both, ref)
  testthat::expect_identical(res_x, ref)
  testthat::expect_identical(res_y, ref)
  testthat::expect_s3_class(res_both, "tbl_df")
  testthat::expect_false(inherits(res_both, "data.table"))
  testthat::expect_null(attr(res_both, ".internal.selfref"))
  testthat::expect_identical(names(x_dt), snap_x)
  testthat::expect_identical(names(y_dt), snap_y)

  # 0-row data.table x still returns clean tibble without .internal.selfref
  res_empty <- whep:::.nld_left_join(x_dt[0L, ], y_dt, by = "a")
  testthat::expect_identical(nrow(res_empty), 0L)
  testthat::expect_s3_class(res_empty, "tbl_df")
  testthat::expect_false(inherits(res_empty, "data.table"))
  testthat::expect_null(attr(res_empty, ".internal.selfref"))

  # Duplicate keys in data.table y still abort cleanly
  dup_y <- data.table::rbindlist(list(y_dt, y_dt[1L, ]))
  testthat::expect_error(
    whep:::.nld_left_join(x_dt, dup_y, by = "a"),
    "Duplicate join keys"
  )
})
