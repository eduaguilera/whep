testthat::test_that("build_grassland_land_extension example has expected structure", {
  testthat::skip_if_not_installed("pointblank")
  result <- whep::build_grassland_land_extension(example = TRUE)

  pointblank::expect_col_exists(
    result,
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "impact_u",
      "method_grassland",
      "luh2_horizon_source"
    )
  )
  pointblank::expect_col_vals_gt(result, "impact_u", 0)
})

testthat::test_that("luh2 occupation sums grass area and drops crops and fallow", {
  primary_prod <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~unit, ~value,
    2000L, 10L, 3000L, "ha", 1000, # grassland
    2000L, 10L, 3000L, "ha", 500, # grassland, second prod item
    2000L, 10L, 3003L, "ha", 9999, # fallow, excluded
    2000L, 10L, 2511L, "ha", 7777, # wheat crop, excluded
    2000L, 10L, 3000L, "tonnes", 4242 # grass biomass, excluded (not ha)
  )

  result <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "occupation",
    data = list(primary_prod = primary_prod)
  )

  testthat::expect_equal(nrow(result), 1L)
  testthat::expect_equal(result$item_cbs_code, 3000L)
  testthat::expect_equal(result$impact_u, 1500)
  testthat::expect_equal(result$method_grassland, "occupation")
})

testthat::test_that("faostat_pasture filters item 6655 from the landuse pin", {
  landuse <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Year, ~Value,
    10, 6655, "Area", 2000, 50000, # Australia perm. pasture (1000 ha)
    10, 6620, "Area", 2000, 9999, # cropland -> excluded (wrong item)
    351, 6655, "Area", 2000, 40000 # China aggregate -> unmapped, excluded
  )

  result <- whep::build_grassland_land_extension(
    source = "faostat_pasture",
    data = list(landuse = landuse)
  )

  testthat::expect_equal(nrow(result), 1L)
  testthat::expect_false("area_code" %in% names(result))
  testthat::expect_equal(result$polity_code, "AUS-1901-2025")
  testthat::expect_equal(result$impact_u, 5e7)
  testthat::expect_true(all(result$item_cbs_code == 3000L))
  testthat::expect_equal(result$method_grassland, "occupation")
})

testthat::test_that("faostat_pasture drops aggregates via the polity crosswalk", {
  # China 351 is a statistical aggregate (its NA iso3c also has no polity), while
  # dissolved-state reporting areas (Czechoslovakia 51, USSR 228) DO carry an
  # iso3c but only overlap successors out of time, so they map to real polities
  # and must be kept. The old `!is.na(iso3c)` heuristic could not tell these
  # apart from a true aggregate; the crosswalk can.
  landuse <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Year, ~Value,
    68, 6655, "Area", 1985, 1000, # France -> real polity, kept
    51, 6655, "Area", 1985, 2000, # Czechoslovakia -> real polity (1985), kept
    351, 6655, "Area", 1985, 9999 # China aggregate -> unmapped, dropped
  )

  result <- whep::build_grassland_land_extension(
    source = "faostat_pasture",
    data = list(landuse = landuse)
  )

  testthat::expect_false("area_code" %in% names(result))
  testthat::expect_setequal(
    result$polity_code,
    c("FRA-1919-2025", "F51-1947-1993")
  )
})

testthat::test_that("faostat_pasture keeps small territories under own polities", {
  # Small territories that FABIO buckets into Rest of World (e.g. American
  # Samoa 5, Andorra 6) stay under their own native polities in WHEP (#680).
  landuse <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Year, ~Value,
    5, 6655, "Area", 2000, 3, # American Samoa
    6, 6655, "Area", 2000, 7 # Andorra
  )

  result <- whep::build_grassland_land_extension(
    source = "faostat_pasture",
    data = list(landuse = landuse)
  ) |>
    dplyr::arrange(.data$polity_code)

  testthat::expect_false("area_code" %in% names(result))
  testthat::expect_equal(
    result$polity_code,
    c("AND-1800-2025", "ASM-1900-2025")
  )
  # Each territory keeps its own area: 7 and 3 thousand ha = 7000 and 3000 ha.
  testthat::expect_equal(result$impact_u, c(7e3, 3e3))
  testthat::expect_false("ROW-1850-2025" %in% result$polity_code)
})

testthat::test_that("active_grazing caps area at grazing intake over yield", {
  primary_prod <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~unit, ~value,
    2000L, 10L, 3000L, "ha", 1000, # capped by intake
    2000L, 20L, 3000L, "ha", 100 # uncapped (intake implies more)
  )
  feed_intake <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~feed_type, ~intake_dry_matter,
    2000L, 10L, 3000L, "grass", 1000, # 1000 / 2 = 500 ha, below 1000
    2000L, 20L, 3000L, "grass", 1000 # 1000 / 2 = 500 ha, above 100
  )

  result <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    usable_grass_yield_dm_t_ha = 2,
    data = list(primary_prod = primary_prod, feed_intake = feed_intake)
  )

  capped <- dplyr::filter(result, .data$polity_code == "AUS-1901-2025")
  uncapped <- dplyr::filter(result, .data$polity_code == "BWA-1966-2025")
  testthat::expect_equal(capped$impact_u, 500)
  testthat::expect_equal(uncapped$impact_u, 100)
  testthat::expect_true(all(result$method_grassland == "active_grazing"))
})

testthat::test_that("active_grazing keeps temporary grassland (item 3002)", {
  # Grass intake is booked under item 3000 only, but occupation also carries
  # temporary grassland (item 3002). Capping against total grassland must keep
  # 3002 instead of zeroing it (issue #195).
  primary_prod <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~unit, ~value,
    2000L, 33L, 3000L, "ha", 600, # permanent grassland (Canada)
    2000L, 33L, 3002L, "ha", 400, # temporary grassland, no intake row
    2000L, 40L, 3000L, "ha", 600, # capped case, permanent (Chile)
    2000L, 40L, 3002L, "ha", 400 # capped case, temporary
  )
  feed_intake <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~feed_type, ~intake_dry_matter,
    2000L, 33L, 3000L, "grass", 3000, # 3000 / 2 = 1500 ha, above total 1000
    2000L, 40L, 3000L, "grass", 1000 # 1000 / 2 = 500 ha, below total 1000
  )

  result <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    usable_grass_yield_dm_t_ha = 2,
    data = list(primary_prod = primary_prod, feed_intake = feed_intake)
  )

  # Uncapped polity: temporary grassland keeps its full area, not zeroed.
  uncapped_temp <- dplyr::filter(
    result,
    .data$polity_code == "CAN-1949-2025",
    .data$item_cbs_code == 3002L
  )
  testthat::expect_equal(uncapped_temp$impact_u, 400)

  # Capped polity: 500 ha total split 600:400 -> 300 permanent, 200 temporary.
  capped_perm <- dplyr::filter(
    result,
    .data$polity_code == "CHL-1902-2025",
    .data$item_cbs_code == 3000L
  )
  capped_temp <- dplyr::filter(
    result,
    .data$polity_code == "CHL-1902-2025",
    .data$item_cbs_code == 3002L
  )
  testthat::expect_equal(capped_perm$impact_u, 300)
  testthat::expect_equal(capped_temp$impact_u, 200)
})

testthat::test_that("active_grazing rejects invalid usable grass yield", {
  primary_prod <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~unit, ~value,
    2000L, 10L, 3000L, "ha", 1000
  )
  feed_intake <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~feed_type, ~intake_dry_matter,
    2000L, 10L, 3000L, "grass", 1000
  )

  testthat::expect_error(
    whep::build_grassland_land_extension(
      grassland_metric = "active_grazing",
      usable_grass_yield_dm_t_ha = -1,
      data = list(primary_prod = primary_prod, feed_intake = feed_intake)
    )
  )
})

# whep#1034. The three defects behind that issue all satisfied their own
# consistency check while an input was missing, so the tests below assert the
# INADEQUACY of the checks this extension would otherwise be judged by, and
# that the supplied-assertion fires where they cannot.

testthat::test_that("no grazing intake joins: every check holds at zero", {
  primary_prod <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~unit, ~value,
    2000L, 10L, 3000L, "ha", 1000,
    2000L, 20L, 3000L, "ha", 100
  )
  # A feed_type vocabulary that moved upstream: nothing says "grass" any more.
  feed_intake <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~feed_type, ~intake_dry_matter,
    2000L, 10L, 3000L, "Grass", 1000,
    2000L, 20L, 3000L, "Grass", 1000
  )
  # What the unguarded code returned, and every property it satisfies.
  zeroed <- dplyr::mutate(primary_prod, impact_u = 0)

  expect_supplied_guard(
    identity = all(zeroed$impact_u >= 0) &&
      all(zeroed$impact_u <= primary_prod$value) &&
      sum(zeroed$impact_u) <= sum(primary_prod$value),
    guard = whep::build_grassland_land_extension(
      source = "luh2",
      grassland_metric = "active_grazing",
      usable_grass_yield_dm_t_ha = 2,
      data = list(primary_prod = primary_prod, feed_intake = feed_intake)
    )
  )
})

testthat::test_that("one country without grazing is still a zero, not an absence", {
  primary_prod <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~unit, ~value,
    2000L, 10L, 3000L, "ha", 1000,
    2000L, 20L, 3000L, "ha", 100
  )
  feed_intake <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~feed_type, ~intake_dry_matter,
    2000L, 10L, 3000L, "grass", 1000
  )

  result <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    usable_grass_yield_dm_t_ha = 2,
    data = list(primary_prod = primary_prod, feed_intake = feed_intake)
  )

  testthat::expect_equal(
    dplyr::filter(result, .data$polity_code == "AUS-1901-2025")$impact_u,
    500
  )
  testthat::expect_equal(
    dplyr::filter(result, .data$polity_code == "BWA-1966-2025")$impact_u,
    0
  )
})

testthat::test_that("a renamed Element label is refused, not returned empty", {
  landuse <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Year, ~Value,
    10, 6655, "Area under cultivation", 2000, 50000
  )
  condition <- tryCatch(
    whep::build_grassland_land_extension(
      source = "faostat_pasture",
      data = list(landuse = landuse)
    ),
    whep_absent_label = function(e) e
  )
  testthat::expect_identical(condition$absent, "Area")
  testthat::expect_match(conditionMessage(condition), "Area under cultivation")
})

testthat::test_that("a missing pasture item code is refused", {
  landuse <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Year, ~Value,
    10, 6621, "Area", 2000, 50000
  )
  condition <- tryCatch(
    whep::build_grassland_land_extension(
      source = "faostat_pasture",
      data = list(landuse = landuse)
    ),
    whep_absent_label = function(e) e
  )
  testthat::expect_identical(condition$absent, "6655")
  testthat::expect_identical(condition$observed, "6621")
})

testthat::test_that("a logical Note in the landuse pin does not move the result", {
  # whep#1178: the registered faostat-landuse pin carries `Note` as an all-NA
  # logical (readr's type guess on an empty column). Nothing here reads it,
  # and this pins that down: the result is the same whichever type it has.
  landuse <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Year, ~Value,
    10,           6655,         "Area",   2000,  50000,
    68,           6655,         "Area",   2000,  1000
  )
  build <- function(note) {
    whep::build_grassland_land_extension(
      source = "faostat_pasture",
      data = list(landuse = dplyr::mutate(landuse, Note = note))
    )
  }

  testthat::expect_identical(build(NA), build(NA_character_))
  testthat::expect_equal(nrow(build(NA)), 2L)
})

testthat::test_that("build_grassland_land_extension supports polity_code without area_code", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2015L, "ESP-1800-2025", 3000L,          "ha",  1000,
    2015L, "SDN-2011-2025", 3000L,          "ha",  2000,
    2015L, "SDN-2011-2025", 3002L,          "ha",  500
  )
  occ <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "occupation",
    data = list(primary_prod = prod)
  )
  testthat::expect_false("area_code" %in% names(occ))
  testthat::expect_true("polity_code" %in% names(occ))
  testthat::expect_equal(sum(occ$impact_u), 3500)

  intake <- tibble::tribble(
    ~year, ~polity_code,    ~feed_type, ~intake_dry_matter,
    2015L, "ESP-1800-2025", "grass",    1030,
    2015L, "SDN-2011-2025", "grass",    2060
  )
  act <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    usable_grass_yield_dm_t_ha = 2.06,
    data = list(primary_prod = prod, feed_intake = intake)
  )
  testthat::expect_false("area_code" %in% names(act))
  testthat::expect_equal(
    act$impact_u[act$polity_code == "ESP-1800-2025"],
    500,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    sum(act$impact_u[act$polity_code == "SDN-2011-2025"]),
    1000,
    tolerance = 1e-6
  )
})

testthat::test_that("grassland extension parity between polity_code and Boundary-1 area_code", {
  prod_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2015L, "ESP-1800-2025", 3000L,          "ha",  1000,
    2015L, "SDN-2011-2025", 3000L,          "ha",  2000,
    2015L, "SDN-2011-2025", 3002L,          "ha",  500,
    2015L, "SSD-2011-2025", 3000L,          "ha",  800
  )
  prod_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~unit, ~value,
    2015L, 203L,       3000L,          "ha",  1000,
    2015L, 276L,       3000L,          "ha",  2000,
    2015L, 276L,       3002L,          "ha",  500,
    2015L, 277L,       3000L,          "ha",  800
  )
  intake_pol <- tibble::tribble(
    ~year, ~polity_code,    ~feed_type, ~intake_dry_matter,
    2015L, "ESP-1800-2025", "grass",    1030,
    2015L, "SDN-2011-2025", "grass",    2060,
    2015L, "SSD-2011-2025", "grass",    4120
  )
  intake_area <- tibble::tribble(
    ~year, ~area_code, ~feed_type, ~intake_dry_matter,
    2015L, 203L,       "grass",    1030,
    2015L, 276L,       "grass",    2060,
    2015L, 277L,       "grass",    4120
  )

  occ_pol <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "occupation",
    data = list(primary_prod = prod_pol)
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)
  occ_area <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "occupation",
    data = list(primary_prod = prod_area)
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)
  testthat::expect_equal(occ_pol, occ_area)
  testthat::expect_false("area_code" %in% names(occ_area))

  act_pol <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    usable_grass_yield_dm_t_ha = 2.06,
    data = list(primary_prod = prod_pol, feed_intake = intake_pol)
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)
  act_area <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    usable_grass_yield_dm_t_ha = 2.06,
    data = list(primary_prod = prod_area, feed_intake = intake_area)
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)
  testthat::expect_equal(act_pol, act_area)

  # faostat_pasture joins natively onto polity_code-only feed_intake.
  landuse <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Year, ~Value,
    276, 6655, "Area", 2015, 2,
    277, 6655, "Area", 2015, 0.8
  )
  fao_act <- whep::build_grassland_land_extension(
    source = "faostat_pasture",
    grassland_metric = "active_grazing",
    usable_grass_yield_dm_t_ha = 2.06,
    data = list(landuse = landuse, feed_intake = intake_pol)
  ) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_false("area_code" %in% names(fao_act))
  testthat::expect_equal(
    fao_act$polity_code,
    c("SDN-2011-2025", "SSD-2011-2025")
  )
  testthat::expect_equal(fao_act$impact_u, c(1000, 800), tolerance = 1e-6)
})

testthat::test_that("polity-native grassland extension conserves footprint totals", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2015L, "ESP-1800-2025", 3000L,          "ha",  600,
    2015L, "SDN-2011-2025", 3000L,          "ha",  400
  )
  ext <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "occupation",
    data = list(primary_prod = prod)
  )
  io <- tibble::tibble(
    year = 2015L,
    Z = list(matrix(c(0, 10, 5, 0), nrow = 2)),
    X = list(c(100, 80)),
    Y = list(matrix(c(95, 0, 0, 70), nrow = 2)),
    labels = list(tibble::tibble(
      index = 1:2,
      polity_code = c("ESP-1800-2025", "SDN-2011-2025"),
      item_cbs_code = c(3000L, 3000L)
    )),
    fd_labels = list(tibble::tibble(
      polity_code = c("ESP-1800-2025", "SDN-2011-2025"),
      fd_col = c("food", "food")
    ))
  )
  fp <- whep::build_footprint(ext, io = io)
  cons <- whep::check_footprint_conservation(
    fp,
    whep::align_extension(ext, io$labels[[1]], 2015L),
    io$labels[[1]],
    io$X[[1]]
  )
  testthat::expect_true(all(cons$status == "ok"))
  testthat::expect_equal(cons$embodied, cons$direct, tolerance = 1e-6)
  testthat::expect_equal(sum(fp$value), 1000, tolerance = 1e-6)
})

# ---- LUH2 grassland horizon policy (#1867) ----------------------------------

testthat::test_that("build_grassland_land_extension warns, errors, or holds beyond LUH2 horizon (#1867)", {
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2021L, "ESP-1800-2025", 3000L,          "ha",  1000,
    2021L, "ESP-1800-2025", 2511L,          "ha",  500,
    2022L, "ESP-1800-2025", 3000L,          "ha",  950,
    2022L, "ESP-1800-2025", 2511L,          "ha",  510,
    2023L, "ESP-1800-2025", 2511L,          "ha",  520
  )

  # Default ("warn") when primary_prod runs to 2023 but grassland ends in 2022.
  w_cond <- NULL
  res_warn <- withCallingHandlers(
    whep::build_grassland_land_extension(
      source = "luh2",
      grassland_metric = "occupation",
      data = list(primary_prod = primary_prod)
    ),
    whep_luh2_areas_horizon = function(w) {
      w_cond <<- w
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_s3_class(w_cond, "whep_luh2_areas_horizon")
  testthat::expect_identical(w_cond$requested_years, 2023L)
  testthat::expect_identical(w_cond$last_year, 2022L)
  testthat::expect_equal(sort(res_warn$year), c(2021L, 2022L))
  testthat::expect_equal(res_warn$impact_u[res_warn$year == 2022L], 950)
  testthat::expect_true(all(res_warn$luh2_horizon_source == "observed"))
  testthat::expect_identical(attr(res_warn, "held_years"), integer(0L))

  # Strict "error" aborts with whep_luh2_areas_horizon.
  e_cond <- tryCatch(
    whep::build_grassland_land_extension(
      source = "luh2",
      grassland_metric = "occupation",
      data = list(primary_prod = primary_prod),
      beyond_horizon = "error"
    ),
    whep_luh2_areas_horizon = function(e) e
  )
  testthat::expect_s3_class(e_cond, "whep_luh2_areas_horizon")
  testthat::expect_identical(e_cond$requested_years, 2023L)
  testthat::expect_identical(e_cond$last_year, 2022L)

  # Explicit "hold_last" carries 2022 into 2023 with provenance stamp and
  # leaves <= 2022 unchanged.
  h_cond <- NULL
  res_hold <- withCallingHandlers(
    whep::build_grassland_land_extension(
      source = "luh2",
      grassland_metric = "occupation",
      data = list(primary_prod = primary_prod),
      beyond_horizon = "hold_last"
    ),
    whep_luh2_areas_horizon_held = function(w) {
      h_cond <<- w
      invokeRestart("muffleWarning")
    }
  ) |>
    dplyr::arrange(.data$year)
  testthat::expect_s3_class(h_cond, "whep_luh2_areas_horizon_held")
  testthat::expect_identical(h_cond$held_years, 2023L)
  testthat::expect_identical(h_cond$last_year, 2022L)
  testthat::expect_equal(res_hold$year, c(2021L, 2022L, 2023L))
  testthat::expect_equal(res_hold$impact_u, c(1000, 950, 950))
  testthat::expect_equal(
    res_hold$luh2_horizon_source,
    c("observed", "observed", "hold_last")
  )
  testthat::expect_identical(attr(res_hold, "held_years"), 2023L)
})

testthat::test_that("build_grassland_land_extension explicit years handles in-horizon, single beyond, and active_grazing (#1867)", {
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2021L, "ESP-1800-2025", 3000L,          "ha",  1000,
    2022L, "ESP-1800-2025", 3000L,          "ha",  950,
    2023L, "ESP-1800-2025", 2511L,          "ha",  520
  )

  # Requesting only an in-horizon year emits NO warning even though
  # primary_prod has 2023 crops.
  testthat::expect_no_warning(
    res_2022 <- whep::build_grassland_land_extension(
      source = "luh2",
      grassland_metric = "occupation",
      data = list(primary_prod = primary_prod),
      years = 2022L
    )
  )
  testthat::expect_equal(res_2022$year, 2022L)
  testthat::expect_equal(res_2022$impact_u, 950)
  testthat::expect_equal(res_2022$luh2_horizon_source, "observed")
  testthat::expect_identical(attr(res_2022, "held_years"), integer(0L))

  # Requesting only 2023 under "warn" warns and returns 0 rows.
  testthat::expect_warning(
    res_2023_warn <- whep::build_grassland_land_extension(
      source = "luh2",
      grassland_metric = "occupation",
      data = list(primary_prod = primary_prod),
      years = 2023L,
      beyond_horizon = "warn"
    ),
    class = "whep_luh2_areas_horizon"
  )
  testthat::expect_equal(nrow(res_2023_warn), 0L)
  testthat::expect_true("luh2_horizon_source" %in% names(res_2023_warn))

  # Requesting 2022:2024 under "hold_last" carries 2022 to both 2023 and 2024
  # and works cleanly with active_grazing.
  feed_intake <- tibble::tribble(
    ~year, ~polity_code,    ~feed_type, ~intake_dry_matter,
    2022L, "ESP-1800-2025", "grass",    1200,
    2023L, "ESP-1800-2025", "grass",    1000,
    2024L, "ESP-1800-2025", "grass",    2400
  )
  testthat::expect_warning(
    res_act <- whep::build_grassland_land_extension(
      source = "luh2",
      grassland_metric = "active_grazing",
      usable_grass_yield_dm_t_ha = 2,
      data = list(primary_prod = primary_prod, feed_intake = feed_intake),
      years = 2022L:2024L,
      beyond_horizon = "hold_last"
    ) |>
      dplyr::arrange(.data$year),
    class = "whep_luh2_areas_horizon_held"
  )
  testthat::expect_equal(res_act$year, 2022L:2024L)
  testthat::expect_equal(res_act$impact_u, c(600, 500, 950))
  testthat::expect_equal(
    res_act$luh2_horizon_source,
    c("observed", "hold_last", "hold_last")
  )
  testthat::expect_identical(attr(res_act, "held_years"), c(2023L, 2024L))
})

testthat::test_that("build_grassland_land_extension enforces beyond_horizon on faostat_pasture when years supplied (#1867)", {
  landuse <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Year, ~Value,
    10, 6655, "Area", 2022, 50000,
    10, 6655, "Area", 2023, 49000
  )
  testthat::expect_error(
    whep::build_grassland_land_extension(
      source = "faostat_pasture",
      data = list(landuse = landuse),
      years = 2024L,
      beyond_horizon = "error"
    ),
    class = "whep_luh2_areas_horizon"
  )
  testthat::expect_warning(
    held <- whep::build_grassland_land_extension(
      source = "faostat_pasture",
      data = list(landuse = landuse),
      years = c(2023L, 2024L),
      beyond_horizon = "hold_last"
    ) |>
      dplyr::arrange(.data$year),
    class = "whep_luh2_areas_horizon_held"
  )
  testthat::expect_equal(held$year, c(2023L, 2024L))
  testthat::expect_equal(held$impact_u, c(4.9e7, 4.9e7))
  testthat::expect_equal(held$luh2_horizon_source, c("observed", "hold_last"))
  testthat::expect_identical(attr(held, "held_years"), 2024L)
})

testthat::test_that(".read_land_areas and .build_grassland enforce beyond_horizon and stamp provenance (#1867)", {
  luh2_fixture <- data.table::as.data.table(
    tibble::tribble(
      ~ISO3, ~Year, ~Land_Use, ~Area_Mha, ~C_stock_Tg,
      "ESP", 2020L, "pastr",   6.0,       60,
      "ESP", 2021L, "pastr",   5.5,       55,
      "ESP", 2022L, "pastr",   5.0,       50,
      "ESP", 2022L, "range",   3.0,       30
    )
  )
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL, ...) {
      if (is.null(years)) {
        return(data.table::copy(luh2_fixture))
      }
      data.table::copy(luh2_fixture[Year %in% years])
    }
  )

  # In-horizon request: zero horizon warning, held_years empty.
  testthat::expect_no_warning(
    land_ok <- suppressMessages(whep:::.read_land_areas(years = 2021L:2022L))
  )
  testthat::expect_identical(attr(land_ok, "held_years"), integer(0L))
  grass_ok <- suppressMessages(whep:::.build_grassland(land_ok))
  testthat::expect_true(all(grass_ok$source == "LUH2_grassland"))

  # Beyond-horizon under default "warn": warns loudly and returns <= 2022 only.
  testthat::expect_warning(
    land_warn <- suppressMessages(whep:::.read_land_areas(years = 2021L:2023L)),
    class = "whep_luh2_areas_horizon"
  )
  testthat::expect_equal(sort(unique(land_warn$year)), c(2021L, 2022L))
  testthat::expect_identical(attr(land_warn, "held_years"), integer(0L))

  # Beyond-horizon under "error": aborts with whep_luh2_areas_horizon.
  testthat::expect_error(
    suppressMessages(whep:::.read_land_areas(
      years = 2021L:2023L,
      beyond_horizon = "error"
    )),
    class = "whep_luh2_areas_horizon"
  )

  # Beyond-horizon under "hold_last": clones 2022 to 2023, tags
  # LUH2_grassland_held in .build_grassland(), and round-trips through
  # build_grassland_land_extension() with luh2_horizon_source == "hold_last".
  testthat::expect_warning(
    land_hold <- suppressMessages(whep:::.read_land_areas(
      years = 2021L:2023L,
      beyond_horizon = "hold_last"
    )),
    class = "whep_luh2_areas_horizon_held"
  )
  testthat::expect_identical(attr(land_hold, "held_years"), 2023L)
  grass_hold <- suppressMessages(whep:::.build_grassland(land_hold)) |>
    dplyr::arrange(.data$year, .data$item_prod_code)
  testthat::expect_equal(
    grass_hold$source[grass_hold$year <= 2022L],
    rep("LUH2_grassland", 3L)
  )
  testthat::expect_equal(
    grass_hold$source[grass_hold$year == 2023L],
    rep("LUH2_grassland_held", 2L)
  )
  testthat::expect_equal(
    sum(grass_hold$value[grass_hold$year == 2023L]),
    sum(grass_hold$value[grass_hold$year == 2022L])
  )
  testthat::expect_no_warning(
    ext_rt <- whep::build_grassland_land_extension(
      source = "luh2",
      data = list(primary_prod = grass_hold)
    ) |>
      dplyr::arrange(.data$year)
  )
  testthat::expect_equal(
    ext_rt$luh2_horizon_source,
    c("observed", "observed", "hold_last")
  )
  testthat::expect_identical(attr(ext_rt, "held_years"), 2023L)

  # Single beyond-horizon year (initial filtered read returns 0 rows) and
  # non-contiguous c(2020, 2023) must hold true archive last_year (2022, not
  # 2020) and never crash on 0 rows.
  testthat::expect_warning(
    land_2023_warn <- suppressMessages(whep:::.read_land_areas(years = 2023L)),
    class = "whep_luh2_areas_horizon"
  )
  testthat::expect_equal(nrow(land_2023_warn), 0L)

  testthat::expect_warning(
    land_noncontig <- suppressMessages(whep:::.read_land_areas(
      years = c(2020L, 2023L),
      beyond_horizon = "hold_last"
    )),
    class = "whep_luh2_areas_horizon_held"
  )
  testthat::expect_equal(
    sum(land_noncontig$Area_Mha[land_noncontig$year == 2023L]),
    8.0
  )
  testthat::expect_equal(
    sum(land_noncontig$Area_Mha[land_noncontig$year == 2020L]),
    6.0
  )
})

testthat::test_that("build_grazing_feed_footprint warns for 2023 beyond LUH2 grassland horizon and stays silent for 2022 (#1867)", {
  primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2022L, "ESP-1800-2025", 3000L,          "ha",  1000,
    2023L, "ESP-1800-2025", 2511L,          "ha",  500
  )
  intake_for <- function(yr) {
    tibble::tibble(
      year = yr,
      polity_code = "ESP-1800-2025",
      live_anim_code = 961L,
      value = 100
    )
  }
  liv_for <- function(yr) {
    tibble::tibble(
      year = yr,
      polity_code = "ESP-1800-2025",
      live_anim_code = 961L,
      item_cbs_code = 2731L,
      value = 100
    )
  }
  no_trade <- tibble::tibble(
    polity_code = character(),
    partner_polity_code = character(),
    item_cbs_code = integer(),
    value = numeric()
  )

  testthat::local_mocked_bindings(
    get_primary_production = function(...) primary_prod
  )

  testthat::expect_no_warning(
    fp_2022 <- whep::build_grazing_feed_footprint(
      year = 2022L,
      data = list(
        grazer_intake = intake_for(2022L),
        livestock_production = liv_for(2022L),
        trade = no_trade
      )
    )
  )
  testthat::expect_equal(sum(fp_2022$value), 1000)

  testthat::expect_warning(
    fp_2023 <- whep::build_grazing_feed_footprint(
      year = 2023L,
      data = list(
        grazer_intake = intake_for(2023L),
        livestock_production = liv_for(2023L),
        trade = no_trade
      )
    ),
    class = "whep_luh2_areas_horizon"
  )
  testthat::expect_equal(nrow(fp_2023), 0L)
})

# whep#1034: moved unit vocabulary on default LUH2 path ----------------------

testthat::test_that("luh2 occupation refuses a moved unit label instead of returning empty", {
  # primary_prod arrives in a moved unit vocabulary ("hectares" instead of
  # "ha"). Unguarded, the filter matches zero rows and returns an empty
  # grassland extension (with a misleading horizon warning) while downstream
  # totals hold vacuously at zero.
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,      ~value,
    2020L, "ESP-1800-2025", 3000L,          "hectares", 1000,
    2020L, "ESP-1800-2025", 3000L,          "tonnes",   2500
  )
  unguarded <- suppressWarnings(
    testthat::with_mocked_bindings(
      whep::build_grassland_land_extension(
        source = "luh2",
        grassland_metric = "occupation",
        data = list(primary_prod = prod)
      ),
      check_labels_supplied = function(data, ...) invisible(data)
    )
  )
  expect_supplied_guard(
    identity = nrow(unguarded) == 0L && sum(unguarded$impact_u) == 0,
    guard = whep::build_grassland_land_extension(
      source = "luh2",
      grassland_metric = "occupation",
      data = list(primary_prod = prod)
    ),
    class = "whep_absent_label"
  )
  cnd <- testthat::expect_error(
    whep::build_grassland_land_extension(
      source = "luh2",
      grassland_metric = "occupation",
      data = list(primary_prod = prod)
    ),
    class = "whep_absent_label"
  )
  testthat::expect_identical(cnd$absent, "ha")
  testthat::expect_true("hectares" %in% cnd$observed)
})

testthat::test_that("luh2 occupation merges mixed observed and held rows into hold_last provenance", {
  prod <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value, ~source,
    2022L, "ESP-1800-2025", 3000L, "ha", 400, "LUH2_grassland",
    2022L, "ESP-1800-2025", 3000L, "ha", 600, "LUH2_grassland",
    2023L, "ESP-1800-2025", 3000L, "ha", 300, "LUH2_grassland",
    2023L, "ESP-1800-2025", 3000L, "ha", 700, "LUH2_grassland_held"
  )
  res <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "occupation",
    data = list(primary_prod = prod)
  ) |>
    dplyr::arrange(.data$year)

  testthat::expect_equal(res$impact_u, c(1000, 1000))
  testthat::expect_equal(res$luh2_horizon_source, c("observed", "hold_last"))
  testthat::expect_identical(attr(res, "held_years"), 2023L)
})

testthat::test_that("active_grazing splits capped total across multiple grass items and zeroes ungrazed polities", {
  prod <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value,
    2020L, "ESP-1800-2025", 3000L, "ha", 600,
    2020L, "ESP-1800-2025", 3002L, "ha", 400,
    2020L, "FRA-1919-2025", 3000L, "ha", 500
  )
  feed <- tibble::tribble(
    ~year, ~polity_code, ~feed_type, ~intake_dry_matter,
    2020L, "ESP-1800-2025", "grass", 1000
  )
  res <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    usable_grass_yield_dm_t_ha = 2,
    data = list(primary_prod = prod, feed_intake = feed)
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)

  # ESP total capped at 1000 / 2 = 500 ha, split 600:400 -> 300 and 200; FRA has 0 intake -> 0.
  testthat::expect_equal(res$impact_u, c(300, 200, 0), tolerance = 1e-12)
})

# ---- Invariants and mechanical bug regression suite -------------------------

testthat::test_that("luh2 occupation and active_grazing satisfy conservation and cap invariants", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
    2019L, "ESP-1800-2025", 3000L,          "ha",     600,
    2019L, "ESP-1800-2025", 3000L,          "ha",     300,
    2019L, "ESP-1800-2025", 3002L,          "ha",     300,
    2019L, "ESP-1800-2025", 3003L,          "ha",     888,
    2019L, "ESP-1800-2025", 2511L,          "ha",     777,
    2019L, "ESP-1800-2025", 3000L,          "tonnes", 999,
    2019L, "FRA-1919-2025", 3000L,          "ha",     400,
    2019L, "FRA-1919-2025", 3002L,          "ha",     100,
    2019L, "SDN-2011-2025", 3000L,          "ha",     750,
    2020L, "ESP-1800-2025", 3000L,          "ha",     950,
    2020L, "ESP-1800-2025", 3002L,          "ha",     250
  )
  feed <- tibble::tribble(
    ~year, ~polity_code,    ~feed_type, ~intake_dry_matter,
    2019L, "ESP-1800-2025", "grass",    800,
    2019L, "ESP-1800-2025", "grass",    400,
    2019L, "ESP-1800-2025", "crop",     5000,
    2019L, "FRA-1919-2025", "grass",    3000,
    2020L, "ESP-1800-2025", "grass",    1200
  )

  occ <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "occupation",
    data = list(primary_prod = prod)
  ) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$item_cbs_code)

  # Key uniqueness, finiteness, non-negativity, and exact grass-ha conservation
  testthat::expect_identical(
    anyDuplicated(occ[, c("year", "polity_code", "item_cbs_code")]),
    0L
  )
  testthat::expect_true(all(is.finite(occ$impact_u) & occ$impact_u >= 0))
  expected_total <- prod |>
    dplyr::filter(
      .data$unit == "ha",
      .data$item_cbs_code %in% c(3000L, 3002L)
    ) |>
    dplyr::pull(.data$value) |>
    sum()
  testthat::expect_equal(sum(occ$impact_u), expected_total)

  act_low_y <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    usable_grass_yield_dm_t_ha = 2,
    data = list(primary_prod = prod, feed_intake = feed)
  ) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$item_cbs_code)
  act_high_y <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    usable_grass_yield_dm_t_ha = 4,
    data = list(primary_prod = prod, feed_intake = feed)
  ) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$item_cbs_code)

  # Bounds: 0 <= active_grazing <= occupation, monotone non-increasing in yield
  testthat::expect_true(all(act_low_y$impact_u >= 0))
  testthat::expect_true(all(act_low_y$impact_u <= occ$impact_u + 1e-12))
  testthat::expect_true(all(act_high_y$impact_u <= act_low_y$impact_u + 1e-12))

  # Per (year, polity_code) cap identity and proportional item split
  occ_by_p <- dplyr::summarise(
    occ,
    occ_tot = sum(.data$impact_u),
    .by = c("year", "polity_code")
  )
  act_by_p <- dplyr::summarise(
    act_low_y,
    act_tot = sum(.data$impact_u),
    .by = c("year", "polity_code")
  )
  fi_by_p <- feed |>
    dplyr::filter(.data$feed_type == "grass") |>
    dplyr::summarise(
      in_tot = sum(.data$intake_dry_matter),
      .by = c("year", "polity_code")
    )
  joined <- occ_by_p |>
    dplyr::left_join(act_by_p, by = c("year", "polity_code")) |>
    dplyr::left_join(fi_by_p, by = c("year", "polity_code")) |>
    dplyr::mutate(
      in_tot = dplyr::coalesce(.data$in_tot, 0),
      expected = pmin(.data$occ_tot, .data$in_tot / 2)
    )
  testthat::expect_equal(joined$act_tot, joined$expected, tolerance = 1e-12)

  esp19_occ <- dplyr::filter(
    occ,
    .data$year == 2019L,
    .data$polity_code == "ESP-1800-2025"
  )
  esp19_act <- dplyr::filter(
    act_low_y,
    .data$year == 2019L,
    .data$polity_code == "ESP-1800-2025"
  )
  testthat::expect_equal(
    esp19_act$impact_u / sum(esp19_act$impact_u),
    esp19_occ$impact_u / sum(esp19_occ$impact_u),
    tolerance = 1e-12
  )
})

testthat::test_that("duplicate/unsorted years are idempotent and empty years return typed 0-row schema", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2021L, "ESP-1800-2025", 3000L,          "ha",  1000,
    2022L, "ESP-1800-2025", 3000L,          "ha",  950
  )

  r_clean <- suppressWarnings(whep::build_grassland_land_extension(
    source = "luh2",
    years = c(2021L, 2023L),
    beyond_horizon = "hold_last",
    data = list(primary_prod = prod)
  )) |>
    dplyr::arrange(.data$year)
  r_dups <- suppressWarnings(whep::build_grassland_land_extension(
    source = "luh2",
    years = c(2023L, 2021L, 2023L),
    beyond_horizon = "hold_last",
    data = list(primary_prod = prod)
  )) |>
    dplyr::arrange(.data$year)
  testthat::expect_identical(r_dups, r_clean)

  testthat::expect_no_warning(
    r_empty <- whep::build_grassland_land_extension(
      source = "luh2",
      years = integer(0L),
      data = list(primary_prod = prod)
    )
  )
  testthat::expect_equal(nrow(r_empty), 0L)
  testthat::expect_identical(typeof(r_empty$impact_u), "double")
  testthat::expect_identical(attr(r_empty, "held_years"), integer(0L))
})

testthat::test_that("active_grazing rejects non-finite usable_grass_yield and validates before remote reads", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2020L, "ESP-1800-2025", 3000L,          "ha",  1000
  )
  feed <- tibble::tribble(
    ~year, ~polity_code,    ~feed_type, ~intake_dry_matter,
    2020L, "ESP-1800-2025", "grass",    1000
  )

  for (bad_yield in list(Inf, -Inf, NaN, NA_real_, 0, -2, c(2, 3), "2")) {
    testthat::expect_error(
      whep::build_grassland_land_extension(
        source = "luh2",
        grassland_metric = "active_grazing",
        usable_grass_yield_dm_t_ha = bad_yield,
        data = list(primary_prod = prod, feed_intake = feed)
      )
    )
  }

  # Invalid yield must abort before invoking get_primary_production() or pin IO.
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  testthat::local_mocked_bindings(
    get_primary_production = function(...) {
      calls$n <- calls$n + 1L
      prod
    },
    get_feed_intake = function(...) {
      calls$n <- calls$n + 1L
      feed
    },
    whep_read_file = function(...) {
      calls$n <- calls$n + 1L
      tibble::tibble()
    }
  )
  testthat::expect_error(
    whep::build_grassland_land_extension(
      source = "luh2",
      grassland_metric = "active_grazing",
      usable_grass_yield_dm_t_ha = -1,
      data = list()
    )
  )
  testthat::expect_identical(calls$n, 0L)
  testthat::expect_error(
    whep::build_grassland_land_extension(
      source = "luh2",
      grassland_metric = "active_grazing",
      usable_grass_yield_dm_t_ha = Inf,
      data = list()
    )
  )
  testthat::expect_identical(calls$n, 0L)
})

testthat::test_that("0-row occupation in active_grazing keeps double impact_u (not logical)", {
  prod_2022 <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2022L, "ESP-1800-2025", 3000L,          "ha",  1000,
    2023L, "ESP-1800-2025", 2511L,          "ha",  500
  )
  feed <- tibble::tribble(
    ~year, ~polity_code,    ~feed_type, ~intake_dry_matter,
    2022L, "ESP-1800-2025", "grass",    1000
  )

  testthat::expect_warning(
    res_zero <- whep::build_grassland_land_extension(
      source = "luh2",
      grassland_metric = "active_grazing",
      years = 2023L,
      beyond_horizon = "warn",
      data = list(primary_prod = prod_2022, feed_intake = feed)
    ),
    class = "whep_luh2_areas_horizon"
  )
  testthat::expect_equal(nrow(res_zero), 0L)
  testthat::expect_identical(typeof(res_zero$impact_u), "double")

  res_nonempty <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    years = 2022L,
    data = list(primary_prod = prod_2022, feed_intake = feed)
  )
  testthat::expect_identical(
    vapply(res_zero, typeof, character(1)),
    vapply(res_nonempty, typeof, character(1))
  )
  combined <- dplyr::bind_rows(res_zero, res_nonempty)
  testthat::expect_identical(nrow(combined), 1L)
})

testthat::test_that("active_grazing never matches NA polity_code keys across tables", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2020L, "ESP-1800-2025", 3000L,          "ha",  1000,
    2020L, NA_character_,   3000L,          "ha",  800
  )
  feed_both <- tibble::tribble(
    ~year, ~polity_code,    ~feed_type, ~intake_dry_matter,
    2020L, "ESP-1800-2025", "grass",    1000,
    2020L, NA_character_,   "grass",    600
  )

  res <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    usable_grass_yield_dm_t_ha = 2,
    data = list(primary_prod = prod, feed_intake = feed_both)
  )
  testthat::expect_equal(
    res$impact_u[is.na(res$polity_code)],
    0
  )
  testthat::expect_equal(
    res$impact_u[!is.na(res$polity_code)],
    500
  )

  # Disjoint real polities plus shared NA must NOT bypass whep_absent_input.
  feed_disjoint <- tibble::tribble(
    ~year, ~polity_code,    ~feed_type, ~intake_dry_matter,
    2020L, "FRA-1919-2025", "grass",    1000,
    2020L, NA_character_,   "grass",    600
  )
  testthat::expect_error(
    whep::build_grassland_land_extension(
      source = "luh2",
      grassland_metric = "active_grazing",
      usable_grass_yield_dm_t_ha = 2,
      data = list(primary_prod = prod, feed_intake = feed_disjoint)
    ),
    class = "whep_absent_input"
  )
})

testthat::test_that("integer area and intake columns sum as double without overflow warnings", {
  prod_big_int <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2020L, "ESP-1800-2025", 3000L,          "ha",  2000000000L,
    2020L, "ESP-1800-2025", 3000L,          "ha",  2000000000L
  )
  testthat::expect_no_warning(
    res_big <- whep::build_grassland_land_extension(
      source = "luh2",
      data = list(primary_prod = prod_big_int)
    )
  )
  testthat::expect_identical(typeof(res_big$impact_u), "double")
  testthat::expect_equal(res_big$impact_u, 4e9)

  prod_small_int <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value, ~source,
    2022L, "ESP-1800-2025", 3000L,          "ha",  1000L,  "LUH2_grassland",
    2023L, "ESP-1800-2025", 3000L,          "ha",  1000L,  "LUH2_grassland_held"
  )
  res_small <- whep::build_grassland_land_extension(
    source = "luh2",
    data = list(primary_prod = prod_small_int)
  )
  testthat::expect_identical(typeof(res_small$impact_u), "double")
  res_small_obs <- whep::build_grassland_land_extension(
    source = "luh2",
    data = list(primary_prod = prod_small_int[1L, ])
  )
  testthat::expect_identical(typeof(res_small_obs$impact_u), "double")

  feed_big_int <- tibble::tribble(
    ~year, ~polity_code,    ~feed_type, ~intake_dry_matter,
    2020L, "ESP-1800-2025", "grass",    2000000000L,
    2020L, "ESP-1800-2025", "grass",    2000000000L
  )
  testthat::expect_no_warning(
    res_fi <- whep::build_grassland_land_extension(
      source = "luh2",
      grassland_metric = "active_grazing",
      usable_grass_yield_dm_t_ha = 2,
      data = list(primary_prod = prod_big_int, feed_intake = feed_big_int)
    )
  )
  testthat::expect_equal(res_fi$impact_u, 2e9)

  fao_int <- tibble::tibble(
    year = c(2000L, 2000L),
    area_code = c(10L, 10L),
    item_cbs_code = c(3000L, 3000L),
    impact_u = c(2000000000L, 2000000000L)
  )
  testthat::expect_no_warning(
    res_fao_int <- whep:::.grassland_faostat_to_polities(fao_int)
  )
  testthat::expect_identical(typeof(res_fao_int$impact_u), "double")
  testthat::expect_equal(res_fao_int$impact_u, 4e9)
})

testthat::test_that("active_grazing does not overflow to Inf on large finite areas", {
  prod_huge <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2020L, "ESP-1800-2025", 3000L,          "ha",  1e200,
    2020L, "FRA-1919-2025", 3000L,          "ha",  1e200
  )
  feed_huge <- tibble::tribble(
    ~year, ~polity_code,    ~feed_type, ~intake_dry_matter,
    2020L, "ESP-1800-2025", "grass",    1e201,
    2020L, "FRA-1919-2025", "grass",    1e200
  )

  res <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    usable_grass_yield_dm_t_ha = 2,
    data = list(primary_prod = prod_huge, feed_intake = feed_huge)
  ) |>
    dplyr::arrange(.data$polity_code)

  testthat::expect_true(all(is.finite(res$impact_u)))
  testthat::expect_equal(res$impact_u, c(1e200, 5e199))
})

testthat::test_that("horizon planners reject non-finite, out-of-range, and fractional years", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2020L, "ESP-1800-2025", 3000L,          "ha",  1000
  )
  luh2_dt <- data.table::data.table(
    ISO3 = "ESP",
    Year = 2020L,
    Land_Use = "pastr",
    Area_Mha = 5.0
  )

  for (bad_yr in list(Inf, -Inf, 3e9, c(2020, Inf), 2020.5, NA_real_)) {
    testthat::expect_error(
      whep::build_grassland_land_extension(
        source = "luh2",
        years = bad_yr,
        data = list(primary_prod = prod)
      )
    )
    testthat::expect_error(
      whep:::.luh2_areas_plan_horizon(bad_yr, 2020L, "warn")
    )
    testthat::expect_error(
      whep:::.luh2_areas_apply_horizon(
        luh2_dt,
        years = bad_yr,
        beyond_horizon = "warn",
        read_all = function() luh2_dt
      )
    )
  }
})

testthat::test_that("non-finite, negative, and logical area or intake values are rejected", {
  base_pp <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2020L, "ESP-1800-2025", 3000L,          "ha",  1000
  )
  base_fi <- tibble::tribble(
    ~year, ~polity_code,    ~feed_type, ~intake_dry_matter,
    2020L, "ESP-1800-2025", "grass",    1000
  )
  base_lu <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Year, ~Value,
    10,           6655,         "Area",   2020,  50
  )

  for (bad_v in list(Inf, -Inf, NaN, -500, TRUE)) {
    pp_bad <- dplyr::mutate(base_pp, value = bad_v)
    testthat::expect_error(
      whep::build_grassland_land_extension(
        source = "luh2",
        data = list(primary_prod = pp_bad)
      )
    )

    lu_bad <- dplyr::mutate(base_lu, Value = bad_v)
    testthat::expect_error(
      whep::build_grassland_land_extension(
        source = "faostat_pasture",
        data = list(landuse = lu_bad)
      )
    )

    fi_bad <- dplyr::mutate(base_fi, intake_dry_matter = bad_v)
    testthat::expect_error(
      whep::build_grassland_land_extension(
        source = "luh2",
        grassland_metric = "active_grazing",
        data = list(primary_prod = base_pp, feed_intake = fi_bad)
      )
    )
  }

  # Non-grass or non-ha rows with negative/Inf values do not break grassland.
  pp_unrelated <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~value,
    2020L, "ESP-1800-2025", 3000L,          "ha",     1000,
    2020L, "ESP-1800-2025", 2511L,          "ha",     -999,
    2020L, "ESP-1800-2025", 3000L,          "tonnes", Inf
  )
  res_ok <- whep::build_grassland_land_extension(
    source = "luh2",
    data = list(primary_prod = pp_unrelated)
  )
  testthat::expect_equal(res_ok$impact_u, 1000)

  # Direct .grassland_active_grazing rejects non-finite / negative occupation.
  occ_bad <- tibble::tibble(
    year = 2020L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 3000L,
    impact_u = Inf,
    luh2_horizon_source = "observed"
  )
  testthat::expect_error(
    whep:::.grassland_active_grazing(occ_bad, base_fi, 2)
  )
})

testthat::test_that("restricted provenance is preserved across helpers without cross-source taint", {
  marker <- tibble::tibble(x = 1, data_access = "restricted")
  pp_pub <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2022L, "ESP-1800-2025", 3000L,          "ha",  1000
  )
  lu_pub <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Year, ~Value,
    10,           6655,         "Area",   2022,  50
  )
  pp_rest <- whep::whep_carry_access(pp_pub, marker)
  lu_rest <- whep::whep_carry_access(lu_pub, marker)

  # Unused key in shared data list must NOT taint public output.
  r_luh2_pub <- whep::build_grassland_land_extension(
    source = "luh2",
    data = list(primary_prod = pp_pub, landuse = lu_rest)
  )
  testthat::expect_identical(whep::whep_data_access(r_luh2_pub), "unknown")

  r_fao_pub <- whep::build_grassland_land_extension(
    source = "faostat_pasture",
    data = list(primary_prod = pp_rest, landuse = lu_pub)
  )
  testthat::expect_identical(whep::whep_data_access(r_fao_pub), "unknown")

  # Used restricted inputs propagate provenance even on 0-row outputs.
  r_0_rest <- whep::build_grassland_land_extension(
    source = "luh2",
    data = list(primary_prod = whep::whep_carry_access(pp_pub[0, ], marker))
  )
  testthat::expect_identical(whep::whep_data_access(r_0_rest), "restricted")

  # .grassland_faostat_to_polities preserves restricted provenance.
  fao_in <- whep::whep_carry_access(
    tibble::tibble(
      year = 2022L,
      area_code = 10L,
      item_cbs_code = 3000L,
      impact_u = 50000
    ),
    marker
  )
  fao_out <- whep:::.grassland_faostat_to_polities(fao_in)
  testthat::expect_identical(whep::whep_data_access(fao_out), "restricted")
  testthat::expect_s3_class(fao_out, "whep_restricted_tbl")

  # .luh2_areas_apply_horizon preserves whep_restricted_dt class & access.
  luh2_base <- data.table::data.table(
    ISO3 = "ESP",
    Year = c(2021L, 2022L),
    Land_Use = "pastr",
    Area_Mha = c(5.5, 5.0)
  )
  luh2_rest_dt <- whep::whep_carry_access(data.table::copy(luh2_base), marker)
  luh2_rest_tbl <- whep::whep_carry_access(tibble::as_tibble(luh2_base), marker)

  h_in <- whep:::.luh2_areas_apply_horizon(
    luh2_rest_dt,
    years = 2022L,
    beyond_horizon = "warn",
    read_all = function() luh2_rest_dt
  )
  testthat::expect_s3_class(h_in$dt, "whep_restricted_dt")
  testthat::expect_identical(whep::whep_data_access(h_in$dt), "restricted")

  h_hold_dt <- suppressWarnings(whep:::.luh2_areas_apply_horizon(
    luh2_rest_dt[0L],
    years = 2023L,
    beyond_horizon = "hold_last",
    read_all = function() luh2_rest_dt
  ))
  testthat::expect_s3_class(h_hold_dt$dt, "whep_restricted_dt")
  testthat::expect_identical(whep::whep_data_access(h_hold_dt$dt), "restricted")

  h_hold_tbl <- suppressWarnings(whep:::.luh2_areas_apply_horizon(
    luh2_rest_tbl[0L, ],
    years = 2023L,
    beyond_horizon = "hold_last",
    read_all = function() luh2_rest_tbl
  ))
  testthat::expect_s3_class(h_hold_tbl$dt, "whep_restricted_dt")
  testthat::expect_identical(
    whep::whep_data_access(h_hold_tbl$dt),
    "restricted"
  )
})

testthat::test_that("data.table inputs never mutate callers or leak .internal.selfref, and empty years filter dt", {
  luh2_dt <- data.table::data.table(
    ISO3 = "ESP",
    Year = c(2021L, 2022L),
    Land_Use = "pastr",
    Area_Mha = c(5.5, 5.0)
  )
  snap_names <- names(luh2_dt)

  # years = integer(0L) must return 0 rows, not all rows of dt.
  h_empty <- whep:::.luh2_areas_apply_horizon(
    luh2_dt,
    years = integer(0L),
    beyond_horizon = "warn",
    read_all = function() luh2_dt
  )
  testthat::expect_equal(nrow(h_empty$dt), 0L)
  testthat::expect_identical(h_empty$held_years, integer(0L))

  # Mutating returned dt must never mutate caller dt.
  h_null <- whep:::.luh2_areas_apply_horizon(
    luh2_dt,
    years = NULL,
    beyond_horizon = "warn",
    read_all = function() luh2_dt
  )
  data.table::setnames(h_null$dt, "Year", "yr_mutated")
  testthat::expect_identical(names(luh2_dt), snap_names)

  # .grassland_apply_horizon returns clean tibble (no DT class / selfref).
  occ_dt <- data.table::data.table(
    year = 2022L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 3000L,
    impact_u = 1000,
    luh2_horizon_source = "observed"
  )
  res_ah <- suppressWarnings(whep:::.grassland_apply_horizon(
    occ_dt,
    target_years = 2022L:2023L,
    filter_years = TRUE,
    beyond_horizon = "hold_last",
    context = "test"
  ))
  testthat::expect_s3_class(res_ah, "tbl_df")
  testthat::expect_false(data.table::is.data.table(res_ah))
  testthat::expect_null(attr(res_ah, ".internal.selfref", exact = TRUE))

  # data.table inputs to build_grassland_land_extension match tibble outputs
  # bit-exact without leaking DT attributes.
  pp_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2020L, "ESP-1800-2025", 3000L,          "ha",  1000,
    2020L, "ESP-1800-2025", 3002L,          "ha",  400
  )
  fi_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~feed_type, ~intake_dry_matter,
    2020L, "ESP-1800-2025", "grass",    1200
  )
  lu_tbl <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Year, ~Value,
    10,           6655,         "Area",   2020,  50
  )
  pp_dt <- data.table::as.data.table(pp_tbl)
  fi_dt <- data.table::as.data.table(fi_tbl)
  lu_dt <- data.table::as.data.table(lu_tbl)

  r_occ_tbl <- whep::build_grassland_land_extension(
    source = "luh2",
    data = list(primary_prod = pp_tbl)
  )
  r_occ_dt <- whep::build_grassland_land_extension(
    source = "luh2",
    data = list(primary_prod = pp_dt)
  )
  testthat::expect_identical(r_occ_dt, r_occ_tbl)
  testthat::expect_null(attr(r_occ_dt, ".internal.selfref", exact = TRUE))

  r_act_tbl <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    data = list(primary_prod = pp_tbl, feed_intake = fi_tbl)
  )
  r_act_dt <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    data = list(primary_prod = pp_dt, feed_intake = fi_dt)
  )
  testthat::expect_identical(r_act_dt, r_act_tbl)
  testthat::expect_null(attr(r_act_dt, ".internal.selfref", exact = TRUE))

  r_fao_tbl <- whep::build_grassland_land_extension(
    source = "faostat_pasture",
    data = list(landuse = lu_tbl)
  )
  r_fao_dt <- whep::build_grassland_land_extension(
    source = "faostat_pasture",
    data = list(landuse = lu_dt)
  )
  testthat::expect_identical(r_fao_dt, r_fao_tbl)
  testthat::expect_null(attr(r_fao_dt, ".internal.selfref", exact = TRUE))
})

testthat::test_that("NA years in primary_prod do not leak into luh2 occupation output", {
  prod <- tibble::tribble(
    ~year,       ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2020L,       "ESP-1800-2025", 3000L,          "ha",  1000,
    NA_integer_, "ESP-1800-2025", 3000L,          "ha",  500
  )
  res <- whep::build_grassland_land_extension(
    source = "luh2",
    data = list(primary_prod = prod)
  )
  testthat::expect_false(anyNA(res$year))
  testthat::expect_equal(nrow(res), 1L)
  testthat::expect_equal(res$impact_u, 1000)

  prod_only_na <- prod[2L, ]
  res_only_na <- whep::build_grassland_land_extension(
    source = "luh2",
    data = list(primary_prod = prod_only_na)
  )
  testthat::expect_equal(nrow(res_only_na), 0L)
})

testthat::test_that("malformed data argument and missing required columns abort cleanly", {
  pp <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2020L, "ESP-1800-2025", 3000L,          "ha",  1000
  )
  lu <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Year, ~Value,
    10,           6655,         "Area",   2020,  50
  )
  fi <- tibble::tribble(
    ~year, ~polity_code,    ~feed_type, ~intake_dry_matter,
    2020L, "ESP-1800-2025", "grass",    1000
  )

  # Bare data.frame or atomic data must abort before remote reads.
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  testthat::local_mocked_bindings(
    get_primary_production = function(...) {
      calls$n <- calls$n + 1L
      pp
    },
    get_feed_intake = function(...) {
      calls$n <- calls$n + 1L
      fi
    },
    whep_read_file = function(...) {
      calls$n <- calls$n + 1L
      lu
    }
  )
  testthat::expect_error(whep::build_grassland_land_extension(data = pp))
  testthat::expect_error(whep::build_grassland_land_extension(data = "bad"))
  testthat::expect_error(whep::build_grassland_land_extension(data = list(pp)))
  testthat::expect_identical(calls$n, 0L)

  # Non-data.frame landuse aborts cleanly (not misleading whep_absent_label).
  err_lu <- tryCatch(
    whep::build_grassland_land_extension(
      source = "faostat_pasture",
      data = list(landuse = 123)
    ),
    error = function(e) e
  )
  testthat::expect_s3_class(err_lu, "error")
  testthat::expect_false(inherits(err_lu, "whep_absent_label"))

  # Missing required columns in primary_prod
  testthat::expect_error(
    whep::build_grassland_land_extension(
      source = "luh2",
      data = list(primary_prod = dplyr::select(pp, -"value"))
    )
  )
  testthat::expect_error(
    whep::build_grassland_land_extension(
      source = "luh2",
      data = list(primary_prod = dplyr::select(pp, -"item_cbs_code"))
    )
  )
  testthat::expect_error(
    whep::build_grassland_land_extension(
      source = "luh2",
      data = list(primary_prod = dplyr::select(pp, -"year"))
    )
  )

  # Missing required columns in landuse
  for (col in c("Value", "Year", "Area Code")) {
    testthat::expect_error(
      whep::build_grassland_land_extension(
        source = "faostat_pasture",
        data = list(landuse = dplyr::select(lu, -dplyr::all_of(col)))
      )
    )
  }

  # Missing required columns in feed_intake (must not raise whep_absent_input)
  for (col in c("feed_type", "intake_dry_matter", "year")) {
    err_fi <- tryCatch(
      whep::build_grassland_land_extension(
        source = "luh2",
        grassland_metric = "active_grazing",
        data = list(
          primary_prod = pp,
          feed_intake = dplyr::select(fi, -dplyr::all_of(col))
        )
      ),
      error = function(e) e
    )
    testthat::expect_s3_class(err_fi, "error")
    testthat::expect_false(inherits(err_fi, "whep_absent_input"))
  }

  # Missing required column in direct .grassland_active_grazing(occupation)
  occ_no_lhs <- tibble::tibble(
    year = 2020L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 3000L,
    impact_u = 1000
  )
  testthat::expect_error(whep:::.grassland_active_grazing(occ_no_lhs, fi, 2))

  # Missing Year column in .luh2_areas_apply_horizon
  testthat::expect_error(
    whep:::.luh2_areas_apply_horizon(
      data.table::data.table(ISO3 = "ESP", Area_Mha = 5.0),
      years = 2020L,
      beyond_horizon = "warn",
      read_all = function() data.table::data.table(ISO3 = "ESP", Year = 2020L)
    )
  )
})
