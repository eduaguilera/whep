testthat::test_that("build_grassland_land_extension example has expected structure", {
  result <- whep::build_grassland_land_extension(example = TRUE)

  pointblank::expect_col_exists(
    result,
    c("year", "area_code", "item_cbs_code", "impact_u", "method_grassland")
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
  testthat::expect_equal(result$area_code, 10L)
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

  testthat::expect_false(351L %in% result$area_code)
  testthat::expect_true(all(c(68L, 51L) %in% result$area_code))
})

testthat::test_that("faostat_pasture collapses ROW territories to a polity key", {
  # Scoped to the explicit fold. WHEP now models the reporting members of
  # bucket 999 in their own right (#459), so there is no Rest-of-World fold
  # by default; what this pins is the fold behaviour itself, which still has
  # to work for anyone reproducing a published-before number.
  withr::local_options(whep.unfold_rest_of_world = "none")
  # Small territories FABIO buckets into Rest of World (e.g. American Samoa 5,
  # Andorra 6) carry an iso3c, so the old filter kept them under their raw
  # FAOSTAT codes -- a different key basis than the LUH2 source. The crosswalk
  # collapses them into the ROW polity_area_code (999), preserving their area but
  # aligning both sources on polity_area_code.
  landuse <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Year, ~Value,
    5, 6655, "Area", 2000, 3, # American Samoa, bucketed into ROW
    6, 6655, "Area", 2000, 7 # Andorra, also bucketed into ROW
  )

  result <- whep::build_grassland_land_extension(
    source = "faostat_pasture",
    data = list(landuse = landuse)
  )

  testthat::expect_equal(result$area_code, 999L)
  # ROW carries both territories: (3 + 7) thousand ha = 10000 ha.
  testthat::expect_equal(result$impact_u, 1e4)
  testthat::expect_false(any(c(5L, 6L) %in% result$area_code))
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

  capped <- dplyr::filter(result, area_code == 10L)
  uncapped <- dplyr::filter(result, area_code == 20L)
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
    2000L, 30L, 3000L, "ha", 600, # permanent grassland
    2000L, 30L, 3002L, "ha", 400, # temporary grassland, no intake row
    2000L, 40L, 3000L, "ha", 600, # capped case, permanent
    2000L, 40L, 3002L, "ha", 400 # capped case, temporary
  )
  feed_intake <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~feed_type, ~intake_dry_matter,
    2000L, 30L, 3000L, "grass", 3000, # 3000 / 2 = 1500 ha, above total 1000
    2000L, 40L, 3000L, "grass", 1000 # 1000 / 2 = 500 ha, below total 1000
  )

  result <- whep::build_grassland_land_extension(
    source = "luh2",
    grassland_metric = "active_grazing",
    usable_grass_yield_dm_t_ha = 2,
    data = list(primary_prod = primary_prod, feed_intake = feed_intake)
  )

  # Uncapped area: temporary grassland keeps its full area, not zeroed.
  uncapped_temp <- dplyr::filter(
    result,
    area_code == 30L,
    item_cbs_code == 3002L
  )
  testthat::expect_equal(uncapped_temp$impact_u, 400)

  # Capped area: 500 ha total split 600:400 -> 300 permanent, 200 temporary.
  capped_perm <- dplyr::filter(result, area_code == 40L, item_cbs_code == 3000L)
  capped_temp <- dplyr::filter(result, area_code == 40L, item_cbs_code == 3002L)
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
    dplyr::filter(result, area_code == 10L)$impact_u,
    500
  )
  testthat::expect_equal(dplyr::filter(result, area_code == 20L)$impact_u, 0)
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
