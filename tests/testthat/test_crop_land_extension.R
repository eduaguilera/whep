test_that("cropland_apportion splits cell cropland by harvested share", {
  gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, 2000L, "ARM-1991-2025", 15L, 600, 0,
    0.25, 50.25, 2000L, "ARM-1991-2025", 27L, 200, 0,
    0.75, 50.25, 2000L, "ARM-1991-2025", 15L, 400, 0
  )
  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 1000,
    0.75, 50.25, 2000L, 500
  )
  items <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L, 2511L,
    27L, 2805L
  )

  res <- whep::build_crop_land_extension(
    gridded_crops,
    gridded_cropland,
    items_prod_full = items
  )

  # cell 1 cropland 1000 split 600:200 -> 750:250; cell 2 (500) all to crop 15
  expect_equal(
    res$impact_u[res$item_cbs_code == 2511L],
    750 + 500
  )
  expect_equal(
    res$impact_u[res$item_cbs_code == 2805L],
    250
  )
  # physical land conserves to total cropland of cells that contain crops
  expect_equal(sum(res$impact_u), 1500)
  expect_true(all(res$method_land == "cropland_apportion"))
})

test_that("intensity_divide divides harvested by multi-cropping factor", {
  gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, 2000L, "ARM-1991-2025", 15L, 600, 200
  )
  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 1000
  )
  multicropping <- tibble::tribble(
    ~lon, ~lat, ~mc_rainfed, ~mc_irrigated,
    0.25, 50.25, 2, 1
  )
  items <- tibble::tribble(~item_prod_code, ~item_cbs_code, 15L, 2511L)

  res <- whep::build_crop_land_extension(
    gridded_crops,
    gridded_cropland,
    items_prod_full = items,
    method = "intensity_divide",
    multicropping = multicropping
  )

  # rainfed 600 at intensity 2 plus irrigated 200 at intensity 1 gives 500
  expect_equal(res$impact_u, 500)
  expect_true(all(res$method_land == "intensity_divide"))
})

test_that("crops without a CBS mapping are dropped with a warning", {
  gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, 2000L, "ARM-1991-2025", 15L, 500, 0,
    0.25, 50.25, 2000L, "ARM-1991-2025", 99L, 500, 0
  )
  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 1000
  )
  items <- tibble::tribble(~item_prod_code, ~item_cbs_code, 15L, 2511L)

  expect_warning(
    res <- whep::build_crop_land_extension(
      gridded_crops,
      gridded_cropland,
      items_prod_full = items
    ),
    "item_cbs_code"
  )
  expect_equal(nrow(res), 1L)
  expect_equal(res$item_cbs_code, 2511L)
})

test_that("intensity_divide requires multicropping", {
  gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, 2000L, "ARM-1991-2025", 15L, 500, 0
  )
  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 1000
  )
  items <- tibble::tribble(~item_prod_code, ~item_cbs_code, 15L, 2511L)

  expect_error(
    whep::build_crop_land_extension(
      gridded_crops,
      gridded_cropland,
      items_prod_full = items,
      method = "intensity_divide"
    ),
    "multicropping"
  )
})

test_that("missing input columns abort", {
  bad <- tibble::tibble(lon = 0, lat = 0)
  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 1000
  )
  expect_error(
    whep::build_crop_land_extension(bad, gridded_cropland),
    "gridded_crops"
  )
})

test_that("get_crop_land_extension(example = TRUE) returns the expected shape", {
  res <- whep::get_crop_land_extension(example = TRUE)
  expect_true(all(
    c("year", "polity_code", "item_cbs_code", "impact_u", "method_land") %in%
      names(res)
  ))
  expect_true(all(res$impact_u > 0))
})

test_that("build_cropgrids_land_extension applies per-crop physical ratio", {
  harvested <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
    2000L, "CAN-1949-2025", 2511L, 1000,
    2000L, "CAN-1949-2025", 2807L, 500
  )
  cropgrids <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "CAN-1949-2025", 2511L, 990, 1000,
    "CAN-1949-2025", 2807L, 400, 500
  )
  res <- whep::build_cropgrids_land_extension(harvested, cropgrids)
  expect_equal(res$impact_u[res$item_cbs_code == 2511L], 990) # ratio 0.99 of 1000
  expect_equal(res$impact_u[res$item_cbs_code == 2807L], 400) # ratio 0.80 of 500
  expect_true(all(res$method_land == "cropgrids"))
})

test_that("build_cropgrids_land_extension falls back to the global item ratio", {
  # polity absent from cropgrids -> use the item's global physical/harvested
  harvested <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
    2000L, "ESP-1800-2025", 2807L, 1000
  )
  cropgrids <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "CAN-1949-2025", 2807L, 800, 1000,
    "FRA-1919-2025", 2807L, 800, 1000
  )
  res <- whep::build_cropgrids_land_extension(harvested, cropgrids)
  expect_equal(res$impact_u, 800) # global ratio 1600/2000 = 0.8
})

test_that("build_cropgrids_land_extension ignores tiny-area CROPGRIDS stubs", {
  # FRA is a few-hectare CROPGRIDS rounding stub with an implausible ratio;
  # below min_cropgrids_ha it must fall through to the global item ratio rather
  # than use (the cap of) its own stub ratio.
  harvested <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
    2000L, "FRA-1919-2025", 2807L, 1000
  )
  cropgrids <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "CAN-1949-2025", 2807L, 900, 1000, # real producer
    "FRA-1919-2025", 2807L, 50, 5 # stub: 5 ha harvested, ratio 10 (would cap to 1.5)
  )
  res <- whep::build_cropgrids_land_extension(harvested, cropgrids)
  # global ratio = (900+50)/(1000+5) = 0.945 -> impact_u ~ 945, NOT 1500
  expect_equal(round(res$impact_u), 945)
})

test_that(".cropgrids_to_polity_area keeps unfolded Sudan codes separate", {
  # With buckets unfolded (#680), Sudan (276) and South Sudan (277) are each
  # their own polity_area_code, so CROPGRIDS preserves both reporting areas
  # separately and neither collapses into Sudan (former) 206.
  cropgrids <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
    276L, 2518L, 999, 1000, # Sudan, sorghum
    277L, 2518L, 240, 300, # South Sudan, sorghum
    33L, 2518L, 500, 1000, # Canada: code == polity_area_code, untouched
    8888L, 2518L, 90, 100 # not in the crosswalk at all
  )
  res <- whep:::.cropgrids_to_polity_area(cropgrids)

  expect_setequal(res$area_code, c(33L, 276L, 277L, 8888L))
  expect_false(206L %in% res$area_code)
  expect_equal(res$physical_ha[res$area_code == 276L], 999)
  expect_equal(res$harvested_ha[res$area_code == 276L], 1000)
  expect_equal(res$physical_ha[res$area_code == 277L], 240)
  expect_equal(res$harvested_ha[res$area_code == 277L], 300)
  expect_equal(res$harvested_ha[res$area_code == 33L], 1000)
  # An area the crosswalk cannot resolve keeps its own code instead of being
  # dropped.
  expect_true(8888L %in% res$area_code)
  # Total physical and harvested area are conserved.
  expect_equal(sum(res$physical_ha), sum(cropgrids$physical_ha))
  expect_equal(sum(res$harvested_ha), sum(cropgrids$harvested_ha))
})

test_that(".cropgrids_to_polity_area is idempotent", {
  # Re-keying an already-re-keyed table must be a no-op rather than aggregate
  # twice.
  cropgrids <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
    276L, 2518L, 999, 1000,
    277L, 2518L, 240, 300,
    206L, 2511L, 300, 305, # already a polity_area_code
    999L, 2807L, 80, 100 # the ROW aggregation bucket
  )
  once <- whep:::.cropgrids_to_polity_area(cropgrids)
  twice <- whep:::.cropgrids_to_polity_area(once)
  expect_equal(twice, once)
})

test_that(".read_cropgrids_land re-keys both CROPGRIDS pins on read", {
  # Both aliases pass through .cropgrids_to_polity_area() on read; with
  # buckets unfolded (#680), 276 and 277 stay distinct and conserve area.
  pin <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
    276L, 2518L, 999, 1000,
    277L, 2518L, 240, 300
  )
  seen <- character()
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) {
      seen <<- c(seen, file_alias)
      pin
    }
  )
  for (source in c("cropgrids", "cropgrids_fallow")) {
    res <- whep:::.read_cropgrids_land(source)
    expect_equal(res$area_code, c(276L, 277L))
    expect_equal(res$physical_ha, c(999, 240))
    expect_equal(res$harvested_ha, c(1000, 300))
  }
  expect_equal(seen, c("cropgrids-land", "cropgrids-fallow-land"))
})

test_that("re-keyed CROPGRIDS gives unfolded areas their own ratio", {
  # With Sudan (276) and South Sudan (277) unfolded (#680), each receives its
  # own CROPGRIDS multi-cropping ratio directly rather than falling through to
  # the global per-item ratio.
  harvested <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
    2020L, "SDN-2011-2025", 2518L, 1000,
    2020L, "SSD-2011-2025", 2518L, 300
  )
  raw_keyed <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
    276L, 2518L, 999, 1000,
    277L, 2518L, 240, 300,
    33L, 2518L, 500, 1000
  )
  out <- whep::build_cropgrids_land_extension(
    harvested,
    whep:::.cropgrids_to_polity_area(raw_keyed)
  ) |>
    dplyr::arrange(.data$polity_code)
  expect_equal(out$polity_code, c("SDN-2011-2025", "SSD-2011-2025"))
  expect_equal(out$impact_u, c(999, 240))
})

test_that("build_cropgrids_land_extension validates harvested columns", {
  cropgrids <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "CAN-1949-2025", 2511L, 990, 1000
  )
  expect_error(
    whep::build_cropgrids_land_extension(
      tibble::tibble(year = 2000L, polity_code = "CAN-1949-2025"),
      cropgrids
    ),
    "harvested"
  )
})

test_that("attribute_fallow_to_crops distributes fallow by allocation weight", {
  cropgrids <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "ARM-1991-2025", 2511L, 500, 500,
    "ARM-1991-2025", 2807L, 400, 400
  )
  fallow_total <- tibble::tribble(~polity_code, ~fallow_ha, "ARM-1991-2025", 200)
  alloc_weight <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~weight,
    "ARM-1991-2025", 2511L, 1, # all weight on wheat
    "ARM-1991-2025", 2807L, 0
  )
  res <- whep::attribute_fallow_to_crops(cropgrids, fallow_total, alloc_weight)
  expect_equal(res$physical_ha[res$item_cbs_code == 2511L], 700) # 500 cropped plus 200 fallow
  expect_equal(res$physical_ha[res$item_cbs_code == 2807L], 400)
  expect_equal(sum(res$physical_ha), 900 + 200)
})

test_that("attribute_fallow_to_crops leaves crops unchanged when fallow is zero", {
  cropgrids <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "ARM-1991-2025", 2511L, 500, 500
  )
  fallow_total <- tibble::tribble(~polity_code, ~fallow_ha, "ARM-1991-2025", 0)
  alloc_weight <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~weight,
    "ARM-1991-2025", 2511L, 1
  )
  res <- whep::attribute_fallow_to_crops(cropgrids, fallow_total, alloc_weight)
  expect_equal(res$physical_ha, 500)
})

test_that("build_hayr_land_extension occupation counts every harvest", {
  # rice double-cropped (200 ha harvested on its fields), wheat single-cropped
  harvested <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
    2000L, "ARM-1991-2025", 2807L, 200,
    2000L, "ARM-1991-2025", 2511L, 100
  )
  season <- tibble::tribble(
    ~item_cbs_code, ~season_months,
    2807L, 5,
    2511L, 8
  )
  # Wheat carries some fallow: the default base is fallow-inclusive, and a
  # fallow table that is zero everywhere is refused under that label.
  fallow <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~fallow_ha,
    2000L, "ARM-1991-2025", 2807L, 0,
    2000L, "ARM-1991-2025", 2511L, 10
  )
  res <- whep::build_hayr_land_extension(harvested, fallow, season)
  # occupation is harvested area times cycle fraction of the year
  expect_equal(res$impact_u[res$item_cbs_code == 2807L], 200 * 5 / 12)
  expect_equal(res$impact_u[res$item_cbs_code == 2511L], 100 * 8 / 12 + 10)
  expect_true(all(res$method_land == "cropgrids_fallow_hayr"))
})

test_that("build_hayr_land_extension adds rotational fallow", {
  harvested <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
    2000L, "ARM-1991-2025", 2511L, 100
  )
  season <- tibble::tribble(~item_cbs_code, ~season_months, 2511L, 6)
  fallow <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~fallow_ha,
    2000L, "ARM-1991-2025", 2511L, 30
  )
  res <- whep::build_hayr_land_extension(harvested, fallow, season)
  # growing 100*6/12 = 50, plus 30 fallow = 80
  expect_equal(res$impact_u, 50 + 30)
})

test_that("build_hayr_land_extension base = 'cropgrids' excludes fallow", {
  harvested <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
    2000L, "ARM-1991-2025", 2807L, 200
  )
  season <- tibble::tribble(~item_cbs_code, ~season_months, 2807L, 6)
  res <- whep::build_hayr_land_extension(
    harvested,
    season = season,
    base = "cropgrids"
  )
  expect_equal(res$impact_u, 200 * 6 / 12) # growing only, no fallow
  expect_true(all(res$method_land == "cropgrids_hayr"))
})

test_that("build_hayr_land_extension drops grass and validates inputs", {
  harvested <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
    2000L, "ARM-1991-2025", 2511L, 100,
    2000L, "ARM-1991-2025", 3000L, 500 # grassland item, excluded
  )
  season <- tibble::tribble(~item_cbs_code, ~season_months, 2511L, 6)
  res <- whep::build_hayr_land_extension(
    harvested,
    season = season,
    base = "cropgrids"
  )
  expect_false(3000L %in% res$item_cbs_code)
  expect_equal(res$item_cbs_code, 2511L)
  expect_error(
    whep::build_hayr_land_extension(
      tibble::tibble(year = 2000L, polity_code = "ARM-1991-2025"),
      season = season,
      base = "cropgrids"
    ),
    "harvested"
  )
})

test_that("build_hayr_land_extension rejects a degenerate season table", {
  harvested <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
    2000L, "ARM-1991-2025", 2807L, 100
  )
  fallow <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~fallow_ha,
    2000L, "ARM-1991-2025", 2807L, 0
  )
  expect_error(
    whep::build_hayr_land_extension(
      harvested,
      fallow,
      tibble::tibble(item_cbs_code = integer(0), season_months = numeric(0))
    ),
    "no usable"
  )
  expect_error(
    whep::build_hayr_land_extension(
      harvested,
      fallow,
      tibble::tribble(~item_cbs_code, ~season_months, 2807L, 5, 2807L, 6)
    ),
    "duplicate"
  )
  expect_error(
    whep::build_hayr_land_extension(
      harvested,
      fallow,
      tibble::tribble(~item_cbs_code, ~season_months, 2807L, 0)
    ),
    "positive"
  )
})

test_that("build_hayr_land_extension warns on crops with no MIRCA season", {
  harvested <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
    2000L, "ARM-1991-2025", 2511L, 100,
    2000L, "ARM-1991-2025", 9998L, 100,
    2000L, "ARM-1991-2025", 9999L, 100
  )
  season <- tibble::tribble(~item_cbs_code, ~season_months, 2511L, 8)
  expect_warning(
    whep::build_hayr_land_extension(
      harvested,
      season = season,
      base = "cropgrids"
    ),
    "no MIRCA season"
  )
})

test_that("build_cropgrids_land_extension drops grass items from crop land", {
  harvested <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
    2000L, "CAN-1949-2025", 2511L, 1000,
    2000L, "CAN-1949-2025", 3000L, 5000 # grassland -> separate grass extension, must drop
  )
  cropgrids <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "CAN-1949-2025", 2511L, 990, 1000
  )
  res <- whep::build_cropgrids_land_extension(harvested, cropgrids)
  expect_false(3000L %in% res$item_cbs_code)
  expect_equal(res$item_cbs_code, 2511L)
})

test_that("build_cropgrids_land_extension warns on the ratio=1 coverage fallback", {
  # two absent items, so the cli pluralization + vector listing is exercised
  harvested <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
    2000L, "CAN-1949-2025", 2511L, 1000,
    2000L, "CAN-1949-2025", 2050L, 1000, # absent from cropgrids -> ratio 1 fallback
    2000L, "CAN-1949-2025", 2051L, 1000 # absent from cropgrids -> ratio 1 fallback
  )
  cropgrids <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "CAN-1949-2025", 2511L, 990, 1000
  )
  expect_warning(
    res <- whep::build_cropgrids_land_extension(harvested, cropgrids),
    "absent from"
  )
  expect_equal(res$impact_u[res$item_cbs_code == 2050L], 1000)
})

test_that("build_crop_land_extension drops grass items", {
  gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, 2000L, "ARM-1991-2025", 15L, 600, 0,
    0.25, 50.25, 2000L, "ARM-1991-2025", 99L, 400, 0
  )
  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 1000
  )
  items <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L, 2511L,
    99L, 3000L # grassland -> must be dropped
  )
  res <- whep::build_crop_land_extension(
    gridded_crops,
    gridded_cropland,
    items_prod_full = items
  )
  expect_false(3000L %in% res$item_cbs_code)
  expect_equal(res$item_cbs_code, 2511L)
})

test_that("gridded_fallow_weights scores rainfed crops by agro-climatic zone", {
  gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~rainfed_ha,
    0.25, 50.25, "ARM-1991-2025", 2511L, 100, # wheat, arid cell
    0.25, 50.25, "ARM-1991-2025", 2536L, 100 # sugar cane (minor), same cell
  )
  grid_aez <- tibble::tribble(~lon, ~lat, ~lgp, ~thermal, 0.25, 50.25, 60, 7L)
  propensity <- tibble::tribble(
    ~item_cbs_code, ~zone, ~fallow_propensity,
    2511L, "arid", 1.0,
    2536L, "arid", 0.1
  )
  w <- whep::gridded_fallow_weights(gridded_crops, grid_aez, propensity)
  expect_equal(w$weight[w$item_cbs_code == 2511L], 100) # 100 ha at propensity 1.0
  expect_equal(w$weight[w$item_cbs_code == 2536L], 10) # 100 ha at propensity 0.1
})

test_that("gridded_fallow_weights uses the cell's agro-climatic zone", {
  # same crop, two cells: arid (high propensity) vs humid (low) -> different weight
  gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~rainfed_ha,
    0.25, 50.25, "ARM-1991-2025", 2511L, 100, # arid cell
    0.75, 50.25, "ARM-1991-2025", 2511L, 100 # humid cell
  )
  grid_aez <- tibble::tribble(
    ~lon, ~lat, ~lgp, ~thermal,
    0.25, 50.25, 60, 7L, # arid zone, LGP below 90
    0.75, 50.25, 320, 7L # humid zone, LGP at least 270
  )
  propensity <- tibble::tribble(
    ~item_cbs_code, ~zone, ~fallow_propensity,
    2511L, "arid", 1.0,
    2511L, "humid", 0.05
  )
  w <- whep::gridded_fallow_weights(gridded_crops, grid_aez, propensity)
  expect_equal(w$weight, 100 * 1.0 + 100 * 0.05) # 105
})

test_that("gridded_fallow_weights default reads the grid-aez pin", {
  gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~rainfed_ha,
    0.25, 50.25, "ARM-1991-2025", 2511L, 100
  )
  asked <- character()
  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      asked <<- c(asked, alias)
      tibble::tribble(~lon, ~lat, ~lgp, ~thermal, 0.25, 50.25, 60, 7L)
    }
  )
  propensity <- tibble::tribble(
    ~item_cbs_code, ~zone, ~fallow_propensity,
    2511L, "arid", 0.5
  )
  w <- whep::gridded_fallow_weights(gridded_crops, propensity = propensity)
  expect_equal(asked, "grid-aez")
  expect_equal(w$weight, 50)
})

# The zone propensities a cell is scored against: tropical_humid and subhumid
# differ, so a cell's weight says which zone it was booked to.
.zone_propensity <- function() {
  tibble::tribble(
    ~item_cbs_code, ~zone, ~fallow_propensity,
    2511L, "arid", 1.0,
    2511L, "tropical_humid", 0.9,
    2511L, "subhumid", 0.2
  )
}

# An AEZ grid on another lattice classifies no crop cell. Every cell then took
# the assumed subhumid zone, and the weights still came out positive for every
# crop, so nothing downstream could see that no climate was read (whep#1034).
test_that("gridded_fallow_weights refuses an AEZ grid that classifies nothing", {
  gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~rainfed_ha,
    0.25, 50.25, "ARM-1991-2025", 2511L, 100,
    0.75, 50.25, "ARM-1991-2025", 2511L, 100
  )
  grid_aez <- tibble::tribble(
    ~lon, ~lat, ~lgp, ~thermal,
    0.3, 50.3, 60, 7L,
    0.8, 50.3, 60, 7L
  )
  unguarded <- testthat::with_mocked_bindings(
    suppressWarnings(
      whep::gridded_fallow_weights(gridded_crops, grid_aez, .zone_propensity())
    ),
    .check_aez_joined = function(joined) joined,
    .package = "whep"
  )

  expect_supplied_guard(
    identity = all(unguarded$weight > 0),
    guard = whep::gridded_fallow_weights(
      gridded_crops,
      grid_aez,
      .zone_propensity()
    )
  )
})

test_that("a crop cell with no AEZ class is booked as subhumid, and says so", {
  gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~rainfed_ha,
    0.25, 50.25, "ARM-1991-2025", 2511L, 100, # arid
    0.75, 50.25, "ARM-1991-2025", 2511L, 40 # not in the AEZ grid
  )
  grid_aez <- tibble::tribble(~lon, ~lat, ~lgp, ~thermal, 0.25, 50.25, 60, 7L)

  expect_warning(
    w <- whep::gridded_fallow_weights(
      gridded_crops,
      grid_aez,
      .zone_propensity()
    ),
    class = "whep_assumed_aez_zone"
  )
  expect_equal(w$weight, 100 * 1.0 + 40 * 0.2)
})

test_that("an unknown growing period is not read as 200 days", {
  # A tropical cell with no LGP used to take 200 days, which is >= 180 and so
  # tropical_humid -- the rice-fallow zone -- on no evidence at all.
  gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~rainfed_ha,
    0.25, 10.25, "ARM-1991-2025", 2511L, 100, # arid
    0.75, 10.25, "ARM-1991-2025", 2511L, 100 # tropical, no LGP
  )
  grid_aez <- tibble::tribble(
    ~lon, ~lat, ~lgp, ~thermal,
    0.25, 10.25, 60, 2L,
    0.75, 10.25, NA, 2L
  )

  expect_warning(
    w <- whep::gridded_fallow_weights(
      gridded_crops,
      grid_aez,
      .zone_propensity()
    ),
    class = "whep_assumed_aez_zone"
  )
  expect_equal(w$weight, 100 * 1.0 + 100 * 0.2)
})

test_that("the grid-aez pin is registered", {
  expect_true("grid-aez" %in% whep::whep_inputs$alias)
})

# --- FAO fallow-inclusive arable / permanent land base ------------------------

# Minimal FAOSTAT RL land-use fixture in the raw pin schema, using real
# single-polity area codes (222 Tunisia, 174 Portugal, 3 Albania, 4 Algeria)
# plus the China aggregate 351 (must be dropped).
.rl_fixture <- function() {
  tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Unit, ~Year, ~Value,
    222, 6620, "Area", "1000 ha", 2020, 4950.5, # TUN cropland
    222, 6621, "Area", "1000 ha", 2020, 2831.3, # TUN arable
    222, 6650, "Area", "1000 ha", 2020, 2119.2, # TUN permanent (reported)
    174, 6620, "Area", "1000 ha", 2020, 1841.0, # PRT cropland
    174, 6621, "Area", "1000 ha", 2020, 972.9, # PRT arable
    174, 6650, "Area", "1000 ha", 2020, 868.1, # PRT permanent (reported)
    3, 6620, "Area", "1000 ha", 2020, 1000.0, # ALB cropland
    3, 6621, "Area", "1000 ha", 2020, 700.0, # ALB arable, no permanent reported
    4, 6620, "Area", "1000 ha", 2020, 500.0, # DZA-code cropland
    4, 6650, "Area", "1000 ha", 2020, 120.0, # permanent, no arable reported
    351, 6620, "Area", "1000 ha", 2020, 99999.0, # China aggregate -> drop
    351, 6621, "Area", "1000 ha", 2020, 88888.0
  )
}

test_that("get_arable_permanent_land reconstructs FAO cropland = arable + permanent", {
  ap <- whep::get_arable_permanent_land(data = .rl_fixture(), years = 2020)
  # arable + permanent == cropland exactly (all fixture rows have arable<=cropland)
  expect_equal(ap$arable_ha + ap$permanent_ha, ap$cropland_ha)
  # missing-permanent country: permanent filled from cropland - arable
  alb <- ap[ap$polity_code == "ALB-1913-2025", ]
  expect_equal(alb$permanent_ha, 300000) # inferred remainder, converted to ha
  # missing-arable country: arable filled from cropland - permanent
  dza <- ap[ap$polity_code == "DZA-1962-2025", ]
  expect_equal(dza$arable_ha, 380000) # inferred remainder, converted to ha
  expect_true(all(ap$source == "fao"))
})

test_that("reported zero land components remain distinct from missing reports", {
  zero_components <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Unit, ~Year, ~Value,
    3, 6620, "Area", "1000 ha", 2020, 10,
    3, 6621, "Area", "1000 ha", 2020, 0,
    4, 6620, "Area", "1000 ha", 2020, 10,
    4, 6650, "Area", "1000 ha", 2020, 0
  )

  ap <- whep::get_arable_permanent_land(
    data = zero_components,
    years = 2020L
  )
  all_permanent <- ap[ap$polity_code == "ALB-1913-2025", ]
  all_arable <- ap[ap$polity_code == "DZA-1962-2025", ]

  expect_equal(all_permanent$arable_ha, 0)
  expect_equal(all_permanent$permanent_ha, 10000)
  expect_equal(all_arable$arable_ha, 10000)
  expect_equal(all_arable$permanent_ha, 0)
})

# whep#716: both land legs resolve onto native `polity_code` via the live
# crosswalk so former Rest-of-World members promoted by whep#628 stay on their
# own polity codes instead of collapsing into `ROW-1850-2025`.
test_that("get_arable_permanent_land keys FAO land on native polity_code", {
  expected <- .promoted_row_members()
  expected_pol <- whep::add_polity_code(tibble::tibble(
    area_code = expected$area_code_expected,
    year = 2020L
  ))$polity_code
  fao <- tibble::tibble(
    `Area Code` = rep(expected$area_code, each = 2L),
    `Item Code` = rep(c(6620, 6621), times = nrow(expected)),
    Element = "Area",
    Unit = "1000 ha",
    Year = 2020,
    Value = rep(c(10, 7), times = nrow(expected))
  )

  ap <- whep::get_arable_permanent_land(data = fao, years = 2020)

  expect_setequal(ap$polity_code, expected_pol)
  expect_false("ROW-1850-2025" %in% ap$polity_code)
  expect_false("area_code" %in% names(ap))
  # Syria (212) files its own FAOSTAT returns and is not a residual territory.
  expect_equal(ap$cropland_ha[ap$polity_code == "SYR-1967-2025"], 10000)
})

test_that("get_arable_permanent_land keys the LUH2 backcast on native polity_code", {
  expected <- .promoted_row_members_iso3()
  expected_pol <- whep::add_polity_code(tibble::tibble(
    area_code = expected$area_code_expected,
    year = 1960L
  ))$polity_code
  fao <- tibble::tibble(
    `Area Code` = rep(expected$area_code_expected, each = 2L),
    `Item Code` = rep(c(6620, 6621), times = nrow(expected)),
    Element = "Area",
    Unit = "1000 ha",
    Year = 1961,
    Value = rep(c(10, 7), times = nrow(expected))
  )
  luh2 <- tibble::tibble(
    ISO3 = rep(expected$area_iso3c, each = 4L),
    Year = rep(c(1960L, 1960L, 1961L, 1961L), times = nrow(expected)),
    Land_Use = rep(c("c3ann", "c3per"), times = 2L * nrow(expected)),
    Area_Mha = rep(c(0.08, 0.02, 0.09, 0.02), times = nrow(expected))
  )

  ap <- whep::get_arable_permanent_land(
    data = fao,
    luh2_data = luh2,
    years = 1960:1961
  )
  pre <- ap[ap$year == 1960L, ]

  expect_setequal(pre$polity_code, expected_pol)
  expect_false("ROW-1850-2025" %in% pre$polity_code)
  expect_true("SYR-1946-1967" %in% pre$polity_code)
})

test_that("get_arable_permanent_land drops the FAOSTAT China aggregate 351", {
  ap <- whep::get_arable_permanent_land(data = .rl_fixture(), years = 2020)
  expect_false(anyNA(ap$polity_code))
  expect_equal(nrow(ap), 4L)
})

test_that("get_arable_permanent_land gives TUN/PRT the physical permanent share (~0.43/0.47, not 0.73)", {
  ap <- whep::get_arable_permanent_land(data = .rl_fixture(), years = 2020)
  tun <- ap[ap$polity_code == "TUN-1881-2025", ]
  prt <- ap[ap$polity_code == "PRT-1800-2025", ]
  tun_share <- tun$permanent_ha / tun$cropland_ha
  prt_share <- prt$permanent_ha / prt$cropland_ha
  # Tunisia physical permanent share is ~0.43, NOT the ~0.73 of harvested-area
  # methods.
  expect_gt(tun_share, 0.40)
  expect_lt(tun_share, 0.46)
  expect_lt(tun_share, 0.60) # unambiguously below the harvested-area 0.73
  # Portugal recent permanent share ~0.47, no spurious step change.
  expect_gt(prt_share, 0.40)
  expect_lt(prt_share, 0.50)
})

test_that("get_arable_permanent_land backcasts pre-1961 from LUH2, spliced at 1961", {
  fao <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Unit, ~Year, ~Value,
    222, 6620, "Area", "1000 ha", 1961, 4000.0, # TUN cropland 1961
    222, 6621, "Area", "1000 ha", 1961, 3000.0 # TUN arable 1961 (perm frac 0.25)
  )
  # LUH2 fixture for Tunisia (iso3c TUN -> polity 222): flat perennial fraction,
  # cropland shrinking backwards.
  luh2 <- tibble::tribble(
    ~ISO3, ~Year, ~Land_Use, ~Area_Mha,
    "TUN", 1959, "c3ann", 0.75, "TUN", 1959, "c3per", 0.25,
    "TUN", 1960, "c3ann", 0.78, "TUN", 1960, "c3per", 0.26,
    "TUN", 1961, "c3ann", 0.80, "TUN", 1961, "c3per", 0.27
  )
  ap <- whep::get_arable_permanent_land(
    data = fao,
    luh2_data = luh2,
    years = 1959:1961
  )
  pre <- ap[ap$year < 1961, ]
  expect_true(all(pre$source == "luh2"))
  expect_true(all(ap$year[ap$source == "fao"] >= 1961))
  # splice continuity: 1960 cropland is close to the FAO 1961 level, no jump
  c1960 <- ap$cropland_ha[ap$year == 1960]
  c1961 <- ap$cropland_ha[ap$year == 1961]
  expect_lt(abs(c1960 - c1961) / c1961, 0.05)
  # perennial fraction spliced to the FAO 1961 value (0.25) at the boundary
  s1960 <- ap$permanent_ha[ap$year == 1960] / ap$cropland_ha[ap$year == 1960]
  expect_lt(abs(s1960 - 0.25), 0.02)
})

test_that("land-base readers accept snake case without mutating supplied data tables", {
  fao <- data.table::data.table(
    area_code = c(3L, 3L),
    item_code = c(6620L, 6621L),
    element = "Area",
    unit = "1000 ha",
    year = 2020L,
    value = c(10, 7)
  )
  fao_names <- names(fao)
  ap <- whep::get_arable_permanent_land(data = fao, years = 2020L)

  expect_named(fao, fao_names)
  expect_equal(ap$arable_ha, 7000)
  expect_equal(ap$permanent_ha, 3000)

  luh2 <- data.table::data.table(
    ISO3 = c("TUN", "PRT", "PRT"),
    Year = 1960L,
    Land_Use = c("c3ann", "c3ann", "c3per"),
    Area_Mha = c(1, 1, 0.2)
  )
  luh2_names <- names(luh2)
  cft <- whep:::.read_luh2_cft(luh2)
  tun <- cft[cft$polity_code == "TUN-1881-2025", ]

  expect_named(luh2, luh2_names)
  expect_equal(tun$annual, 1e6)
  expect_equal(tun$perennial, 0)
  expect_equal(tun$luh2_cropland, 1e6)
})

# Fixtures for the per-crop FAO-arable fallow extension.
.fao_fallow_items <- function() {
  tibble::tribble(
    ~item_cbs_code, ~Herb_Woody,
    2511L, "Herbaceous", # wheat (arable)
    2513L, "Herbaceous", # barley (arable)
    2514L, "Herbaceous", # maize (arable)
    2560L, "Woody" # perennial crops such as coconuts and olives
  )
}

# No temporary grassland in the scenario: passed to opt out of CBS 3002 netting
# so reconciliation-mechanics tests stay pin-free (a NULL default would build
# the real grassland occupation extension).
.no_temp_grassland <- function() {
  tibble::tribble(
    ~area_code, ~year, ~item_cbs_code, ~impact_u
  )
}

test_that("build_fao_arable_fallow_extension distributes fallow summing to fallow_total", {
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2020L, 1L, 2511L, 300,
    2020L, 1L, 2513L, 200
  )
  ap <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    1L, 2020L, 600, 0
  )
  res <- whep::build_fao_arable_fallow_extension(
    base_extension = base,
    arable_permanent = ap,
    temporary_grassland = .no_temp_grassland(),
    items_prod_full = .fao_fallow_items()
  )
  # fallow_total = 600 - (300 + 200) = 100, distributed by cropped area share
  expect_equal(sum(res$impact_u), 600) # matches the FAO arable total
  expect_equal(sum(res$impact_u) - sum(base$impact_u), 100) # adds all fallow
  expect_equal(res$impact_u[res$item_cbs_code == 2511L], 360) # wheat share
  expect_equal(res$impact_u[res$item_cbs_code == 2513L], 240) # barley share
  expect_true(all(res$method_land == "fao_arable_fallow"))
})

test_that("build_fao_arable_fallow_extension gives perennials zero fallow and scales them to FAO permanent", {
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2020L, 1L, 2511L, 300, # wheat (arable)
    2020L, 1L, 2560L, 100 # coconuts (perennial)
  )
  ap <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    1L, 2020L, 500, 150
  )
  res <- whep::build_fao_arable_fallow_extension(
    base_extension = base,
    arable_permanent = ap,
    temporary_grassland = .no_temp_grassland(),
    items_prod_full = .fao_fallow_items()
  )
  wheat <- res$impact_u[res$item_cbs_code == 2511L]
  coco <- res$impact_u[res$item_cbs_code == 2560L]
  # all fallow (200) goes to the arable crop; none to the perennial
  expect_equal(wheat, 500) # 300 + fallow 200
  # perennial only scaled to FAO permanent (150), no fallow term
  expect_equal(coco, 150) # 100 * 150 / 100, not 100 + fallow
  expect_equal(sum(res$impact_u[res$item_cbs_code == 2511L]), 500) # arable == FAO arable
})

test_that("build_fao_arable_fallow_extension leaves intensity-1 arable (FRA/USA-like) unchanged", {
  # harvested-derived arable already equals FAO arable: no fallow to add.
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2020L, 1L, 2511L, 480,
    2020L, 1L, 2514L, 20,
    2020L, 1L, 2560L, 10
  )
  ap <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    1L, 2020L, 500, 10
  )
  res <- whep::build_fao_arable_fallow_extension(
    base_extension = base,
    arable_permanent = ap,
    temporary_grassland = .no_temp_grassland(),
    items_prod_full = .fao_fallow_items()
  )
  expect_equal(res$impact_u[res$item_cbs_code == 2511L], 480) # unchanged
  expect_equal(res$impact_u[res$item_cbs_code == 2514L], 20) # unchanged
  expect_equal(res$impact_u[res$item_cbs_code == 2560L], 10) # perennial unchanged
})

test_that("build_fao_arable_fallow_extension scales arable down when cropped physical exceeds FAO arable", {
  # heavy multi-cropping / inflated fodder: cropped arable (800) > FAO arable
  # (600); no fallow to add, so arable is scaled down to the FAO physical
  # container instead.
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2020L, 1L, 2511L, 600,
    2020L, 1L, 2513L, 200
  )
  ap <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    1L, 2020L, 600, 0
  )
  res <- whep::build_fao_arable_fallow_extension(
    base_extension = base,
    arable_permanent = ap,
    temporary_grassland = .no_temp_grassland(),
    items_prod_full = .fao_fallow_items()
  )
  expect_equal(sum(res$impact_u), 600) # matches the FAO arable total
  expect_equal(res$impact_u[res$item_cbs_code == 2511L], 450) # wheat share
  expect_equal(res$impact_u[res$item_cbs_code == 2513L], 150) # barley share
})

test_that("fallow weights fall back independently for unsupported areas", {
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2020L, 1L, 2511L, 300,
    2020L, 1L, 2513L, 200,
    2020L, 2L, 2511L, 100,
    2020L, 2L, 2513L, 300,
    2020L, 3L, 2511L, 200,
    2020L, 3L, 2513L, 200
  )
  ap <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    1L, 2020L, 600, 0,
    2L, 2020L, 500, 0,
    3L, 2020L, 500, 0
  )
  weights <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~weight,
    1L, 2511L, 1,
    1L, 2513L, 0,
    2L, 2511L, 0,
    2L, 2513L, 0
  )

  res <- whep::build_fao_arable_fallow_extension(
    base_extension = base,
    arable_permanent = ap,
    fallow_weights = weights,
    temporary_grassland = .no_temp_grassland(),
    items_prod_full = .fao_fallow_items()
  )

  totals <- res |>
    dplyr::summarise(impact_u = sum(.data$impact_u), .by = polity_code)
  pol_ord <- c("ARM-1991-2025", "AFG-1919-2025", "ALB-1913-2025")
  expect_equal(
    totals$impact_u[match(pol_ord, totals$polity_code)],
    c(600, 500, 500)
  )
  expect_equal(res$impact_u[res$polity_code == "ARM-1991-2025"], c(400, 200))
  expect_equal(res$impact_u[res$polity_code == "AFG-1919-2025"], c(125, 375))
  expect_equal(res$impact_u[res$polity_code == "ALB-1913-2025"], c(250, 250))
})

test_that("impossible arable reconciliation fails explicitly", {
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2020L, 1L, 2511L, 0
  )
  ap <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    1L, 2020L, 100, 0
  )
  weights <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~weight,
    1L, 2511L, 0
  )

  expect_error(
    whep::build_fao_arable_fallow_extension(
      base_extension = base,
      arable_permanent = ap,
      fallow_weights = weights,
      temporary_grassland = .no_temp_grassland(),
      items_prod_full = .fao_fallow_items()
    ),
    "Arable totals do not reconcile"
  )
})

test_that("invalid custom weights cannot create negative crop areas", {
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2020L, 1L, 2511L, 100,
    2020L, 1L, 2513L, 300
  )
  ap <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    1L, 2020L, 500, 0
  )
  weights <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~weight,
    1L, 2511L, -1,
    1L, 2513L, 2
  )

  res <- whep::build_fao_arable_fallow_extension(
    base_extension = base,
    arable_permanent = ap,
    fallow_weights = weights,
    temporary_grassland = .no_temp_grassland(),
    items_prod_full = .fao_fallow_items()
  )

  expect_equal(res$impact_u, c(125, 375))
  expect_true(all(res$impact_u >= 0))
})

# A country-year whose positive FAO arable land has no arable crop row at all:
# the Marshall Islands (area_code 127) shape, 500 ha of FAO Arable land against
# a crop panel that is perennial only, in every year 1991-2023 (whep#1026).
.unsupported_arable_case <- function() {
  list(
    base = tibble::tribble(
      ~year, ~area_code, ~item_cbs_code, ~impact_u,
      2020L, 127L, 2560L, 900
    ),
    ap = tibble::tribble(
      ~area_code, ~year, ~arable_ha, ~permanent_ha,
      127L, 2020L, 500, 900
    )
  )
}

# The mirror case: positive FAO permanent crops with no perennial base area,
# the Poland / Burkina Faso shape (whep#1026).
.unsupported_perennial_case <- function() {
  list(
    base = tibble::tribble(
      ~year, ~area_code, ~item_cbs_code, ~impact_u,
      2020L, 233L, 2511L, 100
    ),
    ap = tibble::tribble(
      ~area_code, ~year, ~arable_ha, ~permanent_ha,
      233L, 2020L, 100, 50
    )
  )
}

.build_unsupported <- function(case, ...) {
  whep::build_fao_arable_fallow_extension(
    base_extension = case$base,
    arable_permanent = case$ap,
    temporary_grassland = .no_temp_grassland(),
    items_prod_full = .fao_fallow_items(),
    ...
  )
}

test_that("positive land targets require crop support under abort", {
  expect_error(
    .build_unsupported(
      .unsupported_arable_case(),
      unsupported_target = "abort"
    ),
    "without arable crop rows"
  )
  expect_error(
    .build_unsupported(
      .unsupported_perennial_case(),
      unsupported_target = "abort"
    ),
    "without positive perennial base area"
  )
})

test_that("the abort names the argument that would let the build continue", {
  expect_error(
    .build_unsupported(
      .unsupported_arable_case(),
      unsupported_target = "abort"
    ),
    "unsupported_target"
  )
})

test_that("unsupported_target rejects an unknown treatment", {
  expect_error(
    .build_unsupported(.unsupported_arable_case(), unsupported_target = "keep"),
    class = "rlang_error"
  )
})

test_that("area 127's 500 ha of arable land with no crop rows is carried", {
  case <- .unsupported_arable_case()
  expect_warning(
    out <- .build_unsupported(case),
    "No crop row can carry the positive FAO land target"
  )

  expect_equal(out$method_unsupported_target, rep("unallocated", 2L))
  unallocated <- out[is.na(out$item_cbs_code), ]
  expect_equal(nrow(unallocated), 1L)
  expect_equal(unallocated$impact_u, 500)
  expect_equal(unallocated$polity_code, "MHL-1874-2025")
  # The perennial half of the same country-year still reconciles to FAO.
  peren <- out[!is.na(out$item_cbs_code), ]
  expect_equal(sum(peren$impact_u), 900)
  # Nothing is invented and nothing is lost: FAO arable + permanent is exact.
  expect_equal(sum(out$impact_u), 1400)
})

test_that("unallocated carries an unsupported permanent-crop target too", {
  expect_warning(
    out <- .build_unsupported(.unsupported_perennial_case()),
    "No crop row can carry the positive FAO land target"
  )

  unallocated <- out[is.na(out$item_cbs_code), ]
  expect_equal(unallocated$impact_u, 50)
  expect_equal(sum(out$impact_u), 150)
})

test_that("unsupported_target zero drops the target but keeps the rest", {
  expect_warning(
    out <- .build_unsupported(
      .unsupported_arable_case(),
      unsupported_target = "zero"
    ),
    "No crop row can carry the positive FAO land target"
  )

  expect_false(any(is.na(out$item_cbs_code)))
  expect_equal(out$item_cbs_code, 2560L)
  expect_equal(out$impact_u, 900)
  expect_equal(out$method_unsupported_target, "zero")
})

test_that("unsupported_target drop removes the whole country-year", {
  expect_warning(
    out <- .build_unsupported(
      .unsupported_arable_case(),
      unsupported_target = "drop"
    ),
    "No crop row can carry the positive FAO land target"
  )

  expect_equal(nrow(out), 0L)
  expect_true("method_unsupported_target" %in% names(out))
})

test_that("a supported country-year is untouched by any treatment", {
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2020L, 1L, 2511L, 300,
    2020L, 1L, 2560L, 100
  )
  ap <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    1L, 2020L, 600, 200
  )
  treatments <- c("unallocated", "zero", "drop", "abort")
  land <- vapply(
    treatments,
    \(m) {
      out <- whep::build_fao_arable_fallow_extension(
        base_extension = base,
        arable_permanent = ap,
        temporary_grassland = .no_temp_grassland(),
        items_prod_full = .fao_fallow_items(),
        unsupported_target = m
      )
      sum(out$impact_u)
    },
    numeric(1)
  )
  expect_equal(unname(land), rep(800, 4L))
})

test_that("unallocated land is not counted as a crop by the diagnostics", {
  extension <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u, ~temp_grassland_netted_ha,
    2020L, 127L, NA_integer_, 500, 0,
    2020L, 1L, 2003L, 100, 0,
    2020L, 1L, 2511L, 900, 0
  )

  share <- whep::check_fodder_land_share(extension)
  expect_false("MHL-1874-2025" %in% share$polity_code)
  expect_equal(share$arable_ha, 1000)

  composition <- whep::check_arable_composition(extension)
  expect_false("MHL-1874-2025" %in% composition$polity_code)
})

test_that("build_fao_arable_fallow_extension nets temporary grassland (CBS 3002) so crop + CBS 3002 = FAO arable", {
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2020L, 1L, 2511L, 300,
    2020L, 1L, 2513L, 200
  )
  ap <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    1L, 2020L, 600, 0
  )
  # FAO arable 600 already contains 100 ha of temporary grassland (CBS 3002).
  temp <- tibble::tribble(
    ~area_code, ~year, ~item_cbs_code, ~impact_u,
    1L, 2020L, 3002L, 100
  )
  res <- whep::build_fao_arable_fallow_extension(
    base_extension = base,
    arable_permanent = ap,
    temporary_grassland = temp,
    items_prod_full = .fao_fallow_items()
  )
  # ordinary crops reconcile to the netted arable target 600 - 100 = 500
  expect_equal(sum(res$impact_u), 500)
  # the enforced invariant: ordinary crops + CBS 3002 == FAO arable land
  expect_equal(sum(res$impact_u) + sum(temp$impact_u), 600)
})

test_that("build_fao_arable_fallow_extension ignores non-3002 grassland rows (no netting)", {
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2020L, 1L, 2511L, 300,
    2020L, 1L, 2513L, 200
  )
  ap <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    1L, 2020L, 600, 0
  )
  # only permanent pasture (CBS 3000); no temporary grassland to net out
  temp <- tibble::tribble(
    ~area_code, ~year, ~item_cbs_code, ~impact_u,
    1L, 2020L, 3000L, 999
  )
  res <- whep::build_fao_arable_fallow_extension(
    base_extension = base,
    arable_permanent = ap,
    temporary_grassland = temp,
    items_prod_full = .fao_fallow_items()
  )
  expect_equal(sum(res$impact_u), 600) # full FAO arable target, unchanged
})

test_that("build_fao_arable_fallow_extension warns and clamps when CBS 3002 exceeds FAO arable", {
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2020L, 1L, 2511L, 300
  )
  ap <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    1L, 2020L, 400, 0
  )
  # modelled temporary grassland (500) exceeds FAO arable land (400)
  temp <- tibble::tribble(
    ~area_code, ~year, ~item_cbs_code, ~impact_u,
    1L, 2020L, 3002L, 500
  )
  expect_warning(
    res <- whep::build_fao_arable_fallow_extension(
      base_extension = base,
      arable_permanent = ap,
      temporary_grassland = temp,
      items_prod_full = .fao_fallow_items()
    ),
    "exceeds FAO arable"
  )
  # arable target clamped at 0, so no ordinary crop area survives
  expect_equal(nrow(res), 0L)
})

# --- fodder share of the fallow-inclusive arable extension (whep#356) ---------

# Same shape as .fao_fallow_items(), plus the fodder commodity-balance items the
# fallow split treats as ordinary arable crops.
.fao_fodder_items <- function() {
  tibble::tribble(
    ~item_cbs_code, ~Herb_Woody,
    2000L, "Herbaceous", # fodder cereal and grasses
    2003L, "Herbaceous", # fodder mix
    2511L, "Herbaceous", # wheat
    2560L, "Woody" # perennial
  )
}

test_that("check_fodder_land_share reports the fodder share of arable land", {
  extension <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2020L, 10L, 2003L, 700, # fodder mix
    2020L, 10L, 2511L, 300, # wheat
    2020L, 10L, 2560L, 500, # perennial: outside the arable denominator
    2020L, 20L, 2000L, 100, # fodder cereal and grasses
    2020L, 20L, 2511L, 900
  )
  res <- whep::check_fodder_land_share(
    extension,
    items_prod_full = .fao_fodder_items()
  )
  expect_setequal(
    names(res),
    c(
      "year",
      "polity_code",
      "fodder_ha",
      "arable_ha",
      "fodder_share",
      "flagged"
    )
  )
  au <- res[res$polity_code == "AUS-1901-2025", ]
  expect_equal(au$fodder_ha, 700)
  expect_equal(au$arable_ha, 1000) # perennial 2560 excluded
  expect_equal(au$fodder_share, 0.7)
  expect_true(au$flagged)
  ok <- res[res$polity_code == "BWA-1966-2025", ]
  expect_equal(ok$fodder_share, 0.1)
  expect_false(ok$flagged)
})

test_that("check_fodder_land_share honours threshold and perennial-only years", {
  extension <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2020L, "AUS-1901-2025", 2003L,          700,
    2020L, "AUS-1901-2025", 2511L,          300,
    2020L, "FRA-1919-2025", 2560L,          400 # perennial only: no arable land
  )
  lenient <- whep::check_fodder_land_share(
    extension,
    threshold = 0.9,
    items_prod_full = .fao_fodder_items()
  )
  expect_false(any(lenient$flagged))
  # a polity-year with no arable row has no arable attribution to check
  expect_equal(nrow(lenient[lenient$polity_code == "FRA-1919-2025", ]), 0L)
})

test_that("check_fodder_land_share rejects a missing column and a bad threshold", {
  extension <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2020L, 10L, 2003L, 700
  )
  expect_error(
    whep::check_fodder_land_share(dplyr::select(extension, -"impact_u")),
    "impact_u"
  )
  expect_error(
    whep::check_fodder_land_share(extension, threshold = c(0.1, 0.2)),
    "single number"
  )
})

test_that("build_fao_arable_fallow_extension warns when fodder dominates", {
  # Australia's shape: fodder harvested area alone exceeds FAO arable land, so
  # the proportional split hands fodder most of the arable land footprint.
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    1975L, 10L, 2003L, 2100, # fodder mix (reconstructed, implausible)
    1975L, 10L, 2511L, 400 # wheat
  )
  ap <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    10L, 1975L, 1357, 0
  )
  expect_warning(
    res <- whep::build_fao_arable_fallow_extension(
      base_extension = base,
      arable_permanent = ap,
      temporary_grassland = .no_temp_grassland(),
      items_prod_full = .fao_fodder_items()
    ),
    "Fodder crops take over half the arable land"
  )
  # warn-only: the arable total still reconciles to FAO arable land exactly
  expect_equal(sum(res$impact_u), 1357)
  # and the share is passed straight through from the base
  fodder <- res$impact_u[res$item_cbs_code == 2003L]
  expect_equal(fodder / sum(res$impact_u), 2100 / 2500)
})

test_that("build_fao_arable_fallow_extension is quiet when fodder is minor", {
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    1975L, 10L, 2003L, 100,
    1975L, 10L, 2511L, 900
  )
  ap <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    10L, 1975L, 1200, 0
  )
  expect_no_warning(
    whep::build_fao_arable_fallow_extension(
      base_extension = base,
      arable_permanent = ap,
      temporary_grassland = .no_temp_grassland(),
      items_prod_full = .fao_fodder_items()
    )
  )
})

# --- The 2019/2020 seam: netting basis and fodder gap (whep#937, whep#938) ----

# Two panel years for one country, fodder and the netting term present in the
# first and absent in the second: the shape of the real 2019/2020 boundary,
# where EU AgriDB, the only source of both, runs out.
.seam_base <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2019L, 10L, 2003L, 100, # fodder mix
    2019L, 10L, 2511L, 900, # wheat
    2020L, 10L, 2511L, 900 # fodder gone
  )
}

.seam_arable <- function() {
  tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    10L, 2019L, 1200, 0,
    10L, 2020L, 1200, 0
  )
}

# Modelled CBS 3002 for 2019 only, so the netting term switches off at 2020.
.seam_temp_grassland <- function() {
  tibble::tribble(
    ~area_code, ~year, ~item_cbs_code, ~impact_u,
    10L, 2019L, 3002L, 200
  )
}

.seam_extension <- function(...) {
  suppressWarnings(whep::build_fao_arable_fallow_extension(
    base_extension = .seam_base(),
    arable_permanent = .seam_arable(),
    temporary_grassland = .seam_temp_grassland(),
    items_prod_full = .fao_fodder_items(),
    ...
  ))
}

test_that("the default basis and fodder gap reproduce published behaviour", {
  res <- .seam_extension()
  expect_true(all(res$method_temp_grassland == "modelled"))
  expect_true(all(res$method_fodder == "as_reported"))
  # 2019: the netting term fires, so ordinary crops reconcile to 1200 less 200.
  expect_equal(sum(res$impact_u[res$year == 2019L]), 1000)
  # 2020: nothing is netted, so the same crops carry the whole 1200 -- the
  # unflagged method change at the boundary that whep#937 reports.
  expect_equal(sum(res$impact_u[res$year == 2020L]), 1200)
  expect_equal(res$temp_grassland_netted_ha[res$year == 2020L], 0)
})

test_that("temp_grassland_basis rejects an unknown basis", {
  expect_error(
    .seam_extension(temp_grassland_basis = "faostat"),
    class = "rlang_error"
  )
})

test_that("temp_grassland_basis none nets nothing at all", {
  res <- .seam_extension(temp_grassland_basis = "none")
  expect_true(all(res$temp_grassland_netted_ha == 0))
  expect_true(all(res$method_temp_grassland == "none"))
  # Both years now reconcile to the full FAO arable land, so 2019 rises by the
  # 200 ha that whep#349's netting removes.
  expect_equal(sum(res$impact_u[res$year == 2019L]), 1200)
  expect_equal(sum(res$impact_u[res$year == 2020L]), 1200)
})

test_that("temp_grassland_basis fao_official nets official FAO 6633 rows", {
  # Area 2 has a crosswalk row in the shipped polity crosswalk; the value is in
  # 1000 ha, so 0.2 becomes 200 ha, and the imputed row must not be netted.
  fao_rl <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Unit, ~Year, ~Value, ~Flag,
    2L, 6633L, "Area", "1000 ha", 2019L, 0.2, "A",
    2L, 6633L, "Area", "1000 ha", 2020L, 0.3, "A",
    2L, 6633L, "Area", "1000 ha", 2020L, 9.9, "I"
  )
  testthat::local_mocked_bindings(.fetch_fao_rl = function(...) fao_rl)
  official <- whep:::.fao_temp_meadows_ha(official_only = TRUE)
  expect_equal(official$temp_grassland_ha, c(200, 300))
  every_flag <- whep:::.fao_temp_meadows_ha(official_only = FALSE)
  expect_equal(every_flag$temp_grassland_ha, c(200, 10200))

  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2019L, 2L, 2511L, 900,
    2020L, 2L, 2511L, 900
  )
  ap <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    2L, 2019L, 1200, 0,
    2L, 2020L, 1200, 0
  )
  res <- whep::build_fao_arable_fallow_extension(
    base_extension = base,
    arable_permanent = ap,
    items_prod_full = .fao_fodder_items(),
    temp_grassland_basis = "fao_official"
  )
  # Unlike the modelled basis, FAO 6633 covers 2020 too, so the netting term
  # does not switch off at the boundary.
  expect_equal(sum(res$impact_u[res$year == 2019L]), 1000)
  expect_equal(sum(res$impact_u[res$year == 2020L]), 900)
  expect_true(all(res$method_temp_grassland == "fao_official"))
})

test_that("temp_grassland_basis modelled_then_fao keeps the modelled value", {
  fao_rl <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Unit, ~Year, ~Value, ~Flag,
    2L, 6633L, "Area", "1000 ha", 2019L, 0.5, "A",
    2L, 6633L, "Area", "1000 ha", 2020L, 0.5, "A"
  )
  testthat::local_mocked_bindings(.fetch_fao_rl = function(...) fao_rl)
  temp <- tibble::tribble(
    ~area_code, ~year, ~item_cbs_code, ~impact_u,
    2L, 2019L, 3002L, 200
  )
  merged <- whep:::.temporary_grassland_ha(
    temp,
    basis = "modelled_then_fao",
    years = 2019:2020
  )
  merged <- merged[order(merged$year), ]
  # 2019 keeps the modelled 200 rather than FAO's 500; 2020, which the modelled
  # series does not reach, is filled from official FAO 6633.
  expect_equal(merged$temp_grassland_ha, c(200, 500))
})

test_that("fodder_gap drop removes fodder from the whole panel", {
  res <- .seam_extension(fodder_gap = "drop")
  expect_false(any(res$item_cbs_code == 2003L))
  expect_true(all(res$method_fodder == "drop"))
  # The land is not lost: it moves to the ordinary crops, which still reconcile
  # to the netted FAO arable target.
  expect_equal(sum(res$impact_u[res$year == 2019L]), 1000)
  expect_equal(res$impact_u[res$year == 2019L], 1000)
})

test_that("fodder_gap carry_forward extends the last observed fodder area", {
  res <- .seam_extension(fodder_gap = "carry_forward")
  expect_true(all(res$method_fodder == "carry_forward"))
  fodder_2020 <- res$impact_u[res$year == 2020L & res$item_cbs_code == 2003L]
  expect_length(fodder_2020, 1L)
  # 100 of 1000 base hectares carried forward, then rescaled proportionally to
  # the 1200 ha target, i.e. 1200 times 100 over 1000.
  expect_equal(fodder_2020, 120)
  expect_equal(sum(res$impact_u[res$year == 2020L]), 1200)
})

test_that("carry_forward invents no fodder where none was ever reported", {
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2019L, 10L, 2511L, 900,
    2020L, 10L, 2511L, 900
  )
  res <- suppressWarnings(whep::build_fao_arable_fallow_extension(
    base_extension = base,
    arable_permanent = .seam_arable(),
    temporary_grassland = .no_temp_grassland(),
    items_prod_full = .fao_fodder_items(),
    fodder_gap = "carry_forward"
  ))
  expect_false(any(res$item_cbs_code == 2003L))
})

test_that("check_arable_composition names both mid-panel breaks", {
  report <- whep::check_arable_composition(
    .seam_extension(),
    items_prod_full = .fao_fodder_items()
  )
  expect_setequal(report$term, c("fodder", "temp_grassland_netting"))
  expect_true(all(report$broken))
  expect_equal(unique(report$break_year), 2020L)
  expect_equal(unique(report$term_last_year), 2019L)
  expect_equal(unique(report$panel_last_year), 2020L)
  expect_false(any(report$never_present))
})

test_that("check_arable_composition reports a term that never appears", {
  report <- whep::check_arable_composition(
    .seam_extension(temp_grassland_basis = "none"),
    items_prod_full = .fao_fodder_items()
  )
  netting <- report[report$term == "temp_grassland_netting", ]
  expect_true(netting$never_present)
  # Never present is not a mid-panel break, so it is reported without firing.
  expect_false(netting$broken)
  expect_true(is.na(netting$break_year))
})

test_that("check_arable_composition survives an extension with no arable rows", {
  extension <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2020L, 10L, 2560L, 100 # perennial only
  )
  expect_no_warning(
    report <- whep::check_arable_composition(
      extension,
      items_prod_full = .fao_fodder_items()
    )
  )
  expect_equal(nrow(report), 0L)
})

test_that("the build warns once per term that stops inside the panel", {
  expect_warning(
    expect_warning(
      whep::build_fao_arable_fallow_extension(
        base_extension = .seam_base(),
        arable_permanent = .seam_arable(),
        temporary_grassland = .seam_temp_grassland(),
        items_prod_full = .fao_fodder_items()
      ),
      "fodder"
    ),
    "temp_grassland_netting"
  )
})

test_that("no composition warning fires when the terms reach the panel end", {
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2019L, 10L, 2003L, 100,
    2019L, 10L, 2511L, 900,
    2020L, 10L, 2003L, 100,
    2020L, 10L, 2511L, 900
  )
  temp <- tibble::tribble(
    ~area_code, ~year, ~item_cbs_code, ~impact_u,
    10L, 2019L, 3002L, 200,
    10L, 2020L, 3002L, 200
  )
  expect_no_warning(
    whep::build_fao_arable_fallow_extension(
      base_extension = base,
      arable_permanent = .seam_arable(),
      temporary_grassland = temp,
      items_prod_full = .fao_fodder_items()
    )
  )
})

# --- Netting coverage: a missing term is not a zero term (whep#937) -----------

test_that("temp_grassland_source says where the modelled term runs out", {
  res <- .seam_extension()
  by_year <- unique(res[, c("year", "temp_grassland_source")])
  # 2019 has a modelled CBS 3002 row; 2020 has none, and says so instead of
  # reading as a country with no temporary meadows.
  expect_equal(by_year$temp_grassland_source, c("modelled_cbs_3002", "absent"))
})

test_that("temp_grassland_source keeps a measured zero apart from no data", {
  temp <- tibble::tribble(
    ~area_code, ~year, ~item_cbs_code, ~impact_u,
    10L, 2019L, 3002L, 0 # a reported zero, not a missing row
  )
  res <- suppressWarnings(whep::build_fao_arable_fallow_extension(
    base_extension = .seam_base(),
    arable_permanent = .seam_arable(),
    temporary_grassland = temp,
    items_prod_full = .fao_fodder_items()
  ))
  by_year <- unique(
    res[, c("year", "temp_grassland_netted_ha", "temp_grassland_source")]
  )
  expect_equal(by_year$temp_grassland_netted_ha, c(0, 0))
  expect_equal(by_year$temp_grassland_source, c("modelled_cbs_3002", "absent"))
  # The diagnostic reads the source, so the measured zero counts as covered and
  # the switch-off is still found at 2020.
  report <- whep::check_arable_composition(
    res,
    items_prod_full = .fao_fodder_items()
  )
  netting <- report[report$term == "temp_grassland_netting", ]
  expect_equal(netting$term_last_year, 2019L)
  expect_equal(netting$break_year, 2020L)
})

test_that("temp_grassland_source names the source of each filled year", {
  fao_rl <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Unit, ~Year, ~Value, ~Flag,
    2L, 6633L, "Area", "1000 ha", 2019L, 0.5, "A",
    2L, 6633L, "Area", "1000 ha", 2020L, 0.5, "A",
    2L, 6633L, "Area", "1000 ha", 2021L, 0.4, "I"
  )
  testthat::local_mocked_bindings(.fetch_fao_rl = function(...) fao_rl)
  base <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2019L, 2L, 2511L, 900,
    2020L, 2L, 2511L, 900,
    2021L, 2L, 2511L, 900
  )
  ap <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    2L, 2019L, 1200, 0,
    2L, 2020L, 1200, 0,
    2L, 2021L, 1200, 0
  )
  temp <- tibble::tribble(
    ~area_code, ~year, ~item_cbs_code, ~impact_u,
    2L, 2019L, 3002L, 200
  )
  source_of <- function(basis) {
    res <- suppressWarnings(whep::build_fao_arable_fallow_extension(
      base_extension = base,
      arable_permanent = ap,
      temporary_grassland = temp,
      items_prod_full = .fao_fodder_items(),
      temp_grassland_basis = basis
    ))
    res$temp_grassland_source[order(res$year)]
  }
  expect_equal(
    source_of("modelled_then_fao"),
    c("modelled_cbs_3002", "fao_6633_official", "absent")
  )
  expect_equal(
    source_of("fao_official"),
    c("fao_6633_official", "fao_6633_official", "absent")
  )
  expect_equal(
    source_of("fao_all"),
    c("fao_6633_all", "fao_6633_all", "fao_6633_all")
  )
  expect_equal(source_of("none"), rep("not_netted", 3))
})

# ---- whep#1034: absent inputs must not become zeros ------------------------

.hayr_harvested_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
    2000L, "ARM-1991-2025", 2807L, 200,
    2000L, "ARM-1991-2025", 2511L, 100
  )
}

.hayr_season_fixture <- function() {
  tibble::tribble(
    ~item_cbs_code, ~season_months,
    2807L, 5,
    2511L, 8
  )
}

test_that("fallow that lands nowhere cannot ship under the fallow label", {
  # The fallow table is real, but keyed on a polity the harvested rows do
  # not share. Unguarded, every row is cropped-only land stamped
  # `cropgrids_fallow_hayr`, and it is still non-negative and still sums.
  fallow <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~fallow_ha,
    2000L, "AFG-1919-2025", 2807L, 40,
    2000L, "AFG-1919-2025", 2511L, 30
  )
  unguarded <- testthat::with_mocked_bindings(
    whep::build_hayr_land_extension(
      .hayr_harvested_fixture(),
      fallow,
      .hayr_season_fixture()
    ),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  expect_supplied_guard(
    identity = all(unguarded$impact_u >= 0) &&
      isTRUE(all.equal(sum(unguarded$impact_u), 200 * 5 / 12 + 100 * 8 / 12)) &&
      all(unguarded$method_land == "cropgrids_fallow_hayr"),
    guard = whep::build_hayr_land_extension(
      .hayr_harvested_fixture(),
      fallow,
      .hayr_season_fixture()
    )
  )
})

test_that("zero fallow everywhere is refused only under the fallow label", {
  fallow <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~fallow_ha,
    2000L, "ARM-1991-2025", 2807L, 0,
    2000L, "ARM-1991-2025", 2511L, 0
  )
  expect_error(
    whep::build_hayr_land_extension(
      .hayr_harvested_fixture(),
      fallow,
      .hayr_season_fixture()
    ),
    class = "whep_absent_input"
  )
  res <- whep::build_hayr_land_extension(
    .hayr_harvested_fixture(),
    fallow,
    .hayr_season_fixture(),
    base = "cropgrids"
  )
  expect_equal(sum(res$impact_u), 200 * 5 / 12 + 100 * 8 / 12)
})

test_that("a moved harvested-area unit cannot read as no cropland", {
  prod <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value,
    2000L, "ARM-1991-2025", 2511L, "hectares", 100,
    2000L, "ARM-1991-2025", 2511L, "tonnes", 300
  )
  unguarded <- testthat::with_mocked_bindings(
    whep:::.harvested_area_by_cbs(prod),
    check_labels_supplied = function(data, ...) invisible(data)
  )
  expect_supplied_guard(
    identity = nrow(unguarded) == 0L && sum(unguarded$harvested_ha) == 0,
    guard = whep:::.harvested_area_by_cbs(prod),
    class = "whep_absent_label"
  )
})

test_that("crop land extensions support polity_code natively without area_code", {
  gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code,    ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, 2015L, "ESP-1800-2025", 15L,             600,         0,
    0.25, 50.25, 2015L, "ESP-1800-2025", 27L,             200,         0,
    0.75, 50.25, 2015L, "SDN-2011-2025", 15L,             400,         0
  )
  gridded_cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2015L, 1000,
    0.75, 50.25, 2015L, 500
  )
  items <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L, 2511L,
    27L, 2805L
  )

  ext <- whep::build_crop_land_extension(
    gridded_crops,
    gridded_cropland,
    items_prod_full = items
  )
  expect_false("area_code" %in% names(ext))
  expect_true("polity_code" %in% names(ext))
  expect_equal(sum(ext$impact_u), 1500, tolerance = 1e-6)

  harv <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~harvested_ha,
    2015L, "ESP-1800-2025", 2511L,          1000,
    2015L, "SDN-2011-2025", 2807L,          500
  )
  cg <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "ESP-1800-2025", 2511L,          950,          1000,
    "SDN-2011-2025", 2807L,          400,          500
  )
  cg_ext <- whep::build_cropgrids_land_extension(harv, cg)
  expect_false("area_code" %in% names(cg_ext))
  expect_equal(sum(cg_ext$impact_u), 1350, tolerance = 1e-6)

  fallow <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~fallow_ha,
    2015L, "ESP-1800-2025", 2511L,          50,
    2015L, "SDN-2011-2025", 2807L,          20
  )
  hayr <- whep::build_hayr_land_extension(
    harv,
    fallow,
    .hayr_season_fixture()
  )
  expect_false("area_code" %in% names(hayr))
  expect_equal(
    sum(hayr$impact_u),
    1000 * 8 / 12 + 50 + 500 * 5 / 12 + 20,
    tolerance = 1e-6
  )

  # attribute_fallow_to_crops & gridded_fallow_weights on polity_code
  fal_tot <- tibble::tribble(~polity_code, ~fallow_ha, "ESP-1800-2025", 100)
  wt <- whep::gridded_fallow_weights(
    tibble::tribble(
      ~lon, ~lat, ~polity_code, ~item_cbs_code, ~rainfed_ha,
      0.25, 50.25, "ESP-1800-2025", 2511L, 500
    ),
    grid_aez = tibble::tribble(~lon, ~lat, ~lgp, ~thermal, 0.25, 50.25, 100, 7L),
    propensity = tibble::tribble(
      ~item_cbs_code, ~zone, ~fallow_propensity,
      2511L, "semiarid", 0.8
    )
  )
  expect_false("area_code" %in% names(wt))
  attr_fal <- whep::attribute_fallow_to_crops(cg, fal_tot, wt)
  expect_false("area_code" %in% names(attr_fal))
  expect_equal(
    attr_fal$physical_ha[attr_fal$polity_code == "ESP-1800-2025"],
    1050
  )
})

test_that("crop land and hayr extensions match exactly between polity_code and Boundary-1 area_code", {
  gc_pol <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code,    ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, 2015L, "ESP-1800-2025", 15L,             600,         100,
    0.25, 50.25, 2015L, "ESP-1800-2025", 27L,             200,         50,
    0.75, 50.25, 2015L, "SDN-2011-2025", 15L,             400,         0,
    0.75, 50.75, 2015L, "SSD-2011-2025", 15L,             300,         0
  )
  gc_area <- tibble::tribble(
    ~lon, ~lat, ~year, ~area_code, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, 2015L, 203L,       15L,             600,         100,
    0.25, 50.25, 2015L, 203L,       27L,             200,         50,
    0.75, 50.25, 2015L, 276L,       15L,             400,         0,
    0.75, 50.75, 2015L, 277L,       15L,             300,         0
  )
  cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2015L, 1000,
    0.75, 50.25, 2015L, 500,
    0.75, 50.75, 2015L, 400
  )
  mc <- tibble::tribble(
    ~lon, ~lat, ~mc_rainfed, ~mc_irrigated,
    0.25, 50.25, 1.5,         2.0,
    0.75, 50.25, 1.2,         1.0,
    0.75, 50.75, 1.0,         1.0
  )
  items <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L, 2511L,
    27L, 2805L
  )

  for (m in c("cropland_apportion", "intensity_divide")) {
    out_pol <- whep::build_crop_land_extension(
      gc_pol,
      cropland,
      items_prod_full = items,
      method = m,
      multicropping = mc
    )
    out_area <- whep::build_crop_land_extension(
      gc_area,
      cropland,
      items_prod_full = items,
      method = m,
      multicropping = mc
    )
    expect_equal(out_pol, out_area)
    expect_false("area_code" %in% names(out_pol))
    expect_setequal(
      unique(out_pol$polity_code),
      c("ESP-1800-2025", "SDN-2011-2025", "SSD-2011-2025")
    )
  }

  harv_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~harvested_ha,
    2015L, "ESP-1800-2025", 2511L,          1000,
    2015L, "SDN-2011-2025", 2807L,          500,
    2015L, "SSD-2011-2025", 2807L,          300
  )
  harv_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~harvested_ha,
    2015L, 203L,       2511L,          1000,
    2015L, 276L,       2807L,          500,
    2015L, 277L,       2807L,          300
  )
  fal_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~fallow_ha,
    2015L, "ESP-1800-2025", 2511L,          50,
    2015L, "SDN-2011-2025", 2807L,          20,
    2015L, "SSD-2011-2025", 2807L,          15
  )
  fal_area <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~fallow_ha,
    2015L, 203L,       2511L,          50,
    2015L, 276L,       2807L,          20,
    2015L, 277L,       2807L,          15
  )
  hayr_pol <- whep::build_hayr_land_extension(
    harv_pol,
    fal_pol,
    .hayr_season_fixture()
  )
  hayr_area <- whep::build_hayr_land_extension(
    harv_area,
    fal_area,
    .hayr_season_fixture()
  )
  expect_equal(hayr_pol, hayr_area)
  expect_false("area_code" %in% names(hayr_area))
})

test_that(".build_cropgrids_polity matches unfolded SDN, SSD and RoW pin ratios without FABIO folding", {
  # Regression guard: previously `.build_cropgrids_polity()` projected
  # `polity_code` via `.project_to_fabio_regions()`, turning SDN/SSD into 206
  # and Andorra into 999 so none of them matched unfolded CROPGRIDS pin rows
  # (276, 277, 6) and all fell through to the global item ratio.
  harvested <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~harvested_ha,
    2020L, "SDN-2011-2025", 2518L,          1000,
    2020L, "SSD-2011-2025", 2518L,          300,
    2020L, "AND-1800-2025", 2518L,          200
  )
  unfolded_pin <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
    276L,       2518L,          990,          1000, # ratio 0.99
    277L,       2518L,          240,          300, # ratio 0.80
    6L,         2518L,          120,          200, # ratio 0.60
    33L,        2518L,          500,          1000 # pulls global ratio to 0.74
  )
  out <- whep::build_cropgrids_land_extension(
    harvested,
    whep:::.cropgrids_to_polity_area(unfolded_pin)
  ) |>
    dplyr::arrange(.data$polity_code)

  expect_false("area_code" %in% names(out))
  expect_equal(
    out$polity_code,
    c("AND-1800-2025", "SDN-2011-2025", "SSD-2011-2025")
  )
  expect_equal(out$impact_u, c(120, 990, 240))
})

test_that(".harvested_area_by_cbs and .cropgrids_to_polity_area support native polity_code", {
  prod_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2020L, "ESP-1800-2025", 2511L,          "ha",  400,
    2020L, "ESP-1800-2025", 2511L,          "ha",  100,
    2020L, "ESP-1800-2025", 3000L,          "ha",  999,
    2020L, "SDN-2011-2025", 2807L,          "ha",  250
  )
  harv <- whep:::.harvested_area_by_cbs(prod_pol)
  expect_false("area_code" %in% names(harv))
  expect_setequal(harv$polity_code, c("ESP-1800-2025", "SDN-2011-2025"))
  expect_equal(harv$harvested_ha[harv$polity_code == "ESP-1800-2025"], 500)

  cg_pol <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "SDN-2011-2025", 2518L,          600,          600,
    "SDN-2011-2025", 2518L,          390,          400
  )
  cg_norm <- whep:::.cropgrids_to_polity_area(cg_pol)
  expect_false("area_code" %in% names(cg_norm))
  expect_equal(nrow(cg_norm), 1L)
  expect_equal(cg_norm$physical_ha, 990)
  expect_equal(cg_norm$harvested_ha, 1000)
})

test_that("polity-native crop land extension conserves footprint totals", {
  gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code,    ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, 2015L, "ESP-1800-2025", 15L,             600,         0,
    0.75, 50.25, 2015L, "SDN-2011-2025", 15L,             400,         0
  )
  cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2015L, 800,
    0.75, 50.25, 2015L, 500
  )
  items <- tibble::tribble(~item_prod_code, ~item_cbs_code, 15L, 2511L)
  ext <- whep::build_crop_land_extension(
    gridded_crops,
    cropland,
    items_prod_full = items
  )
  io <- tibble::tibble(
    year = 2015L,
    Z = list(matrix(c(0, 15, 5, 0), nrow = 2)),
    X = list(c(100, 80)),
    Y = list(matrix(c(95, 0, 0, 65), nrow = 2)),
    labels = list(tibble::tibble(
      index = 1:2,
      polity_code = c("ESP-1800-2025", "SDN-2011-2025"),
      item_cbs_code = c(2511L, 2511L)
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
  expect_true(all(cons$status == "ok"))
  expect_equal(cons$embodied, cons$direct, tolerance = 1e-6)
  expect_equal(sum(fp$value), 1300, tolerance = 1e-6)
})

# whep#1034: absent-input guards ----------------------------------------------

test_that("attribute_fallow_to_crops refuses fallow_total or alloc_weight that joins nothing", {
  cropgrids <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "ARM-1991-2025", 2511L,          500,          500,
    "ARM-1991-2025", 2807L,          400,          400
  )
  # Case 1: fallow_total keyed on a different polity vocabulary. Unguarded,
  # fal[is.na(fal)] <- 0 drops all 200 ha of fallow while physical_ha >= cropped
  # still holds on every row.
  bad_fallow <- tibble::tribble(
    ~polity_code, ~fallow_ha,
    "ARM",        200
  )
  good_weight <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~weight,
    "ARM-1991-2025", 2511L,          1,
    "ARM-1991-2025", 2807L,          0
  )
  unguarded_fal <- testthat::with_mocked_bindings(
    whep::attribute_fallow_to_crops(cropgrids, bad_fallow, good_weight),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  expect_supplied_guard(
    identity = all(unguarded_fal$physical_ha >= cropgrids$physical_ha) &&
      isTRUE(all.equal(
        sum(unguarded_fal$physical_ha),
        sum(cropgrids$physical_ha)
      )),
    guard = whep::attribute_fallow_to_crops(cropgrids, bad_fallow, good_weight)
  )
  cnd_fal <- expect_error(
    whep::attribute_fallow_to_crops(cropgrids, bad_fallow, good_weight),
    class = "whep_absent_input"
  )
  expect_identical(cnd_fal$absent, "fallow_total")

  # Case 2: fallow_total matches, but alloc_weight uses item_prod_code instead
  # of item_cbs_code. Unguarded, wt[is.na(wt)] <- 0 zeroes all 200 ha of fallow.
  good_fallow <- tibble::tribble(
    ~polity_code,    ~fallow_ha,
    "ARM-1991-2025", 200
  )
  bad_weight <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~weight,
    "ARM-1991-2025", 15L,            1,
    "ARM-1991-2025", 27L,            0
  )
  unguarded_wt <- testthat::with_mocked_bindings(
    whep::attribute_fallow_to_crops(cropgrids, good_fallow, bad_weight),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  expect_supplied_guard(
    identity = all(unguarded_wt$physical_ha >= cropgrids$physical_ha) &&
      isTRUE(all.equal(
        sum(unguarded_wt$physical_ha),
        sum(cropgrids$physical_ha)
      )),
    guard = whep::attribute_fallow_to_crops(cropgrids, good_fallow, bad_weight)
  )
  cnd_wt <- expect_error(
    whep::attribute_fallow_to_crops(cropgrids, good_fallow, bad_weight),
    class = "whep_absent_input"
  )
  expect_identical(cnd_wt$absent, "alloc_weight")

  # Legitimate empty cropgrids and empty fallow_total still pass.
  empty_res <- whep::attribute_fallow_to_crops(
    cropgrids[0L, ],
    good_fallow,
    good_weight
  )
  expect_equal(nrow(empty_res), 0L)
  no_fal_res <- whep::attribute_fallow_to_crops(
    cropgrids,
    good_fallow[0L, ],
    bad_weight
  )
  expect_equal(no_fal_res$physical_ha, cropgrids$physical_ha)
})

test_that("crop land extension helpers handle empty and duplicate-key fallback branches", {
  empty_crops <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    year = integer(),
    polity_code = character(),
    item_prod_code = integer(),
    rainfed_ha = numeric(),
    irrigated_ha = numeric()
  )
  cl <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 1000
  )
  items <- tibble::tribble(~item_prod_code, ~item_cbs_code, 15L, 2511L)
  empty_res <- whep::build_crop_land_extension(
    empty_crops,
    cl,
    items_prod_full = items
  )
  expect_equal(nrow(empty_res), 0L)

  # Duplicate cropgrids key uses first matching row (exact match() parity).
  harv <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
    2000L, "CAN-1949-2025", 2511L, 1000
  )
  cg_dup <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "CAN-1949-2025", 2511L, 800, 1000,
    "CAN-1949-2025", 2511L, 950, 1000
  )
  cg_res <- whep::build_cropgrids_land_extension(harv, cg_dup)
  expect_equal(cg_res$impact_u, 800, tolerance = 1e-12)

  # Empty gridded_crops in gridded_fallow_weights returns 0-row schema.
  empty_gfw <- whep::gridded_fallow_weights(
    tibble::tibble(
      lon = numeric(),
      lat = numeric(),
      polity_code = character(),
      item_cbs_code = integer(),
      rainfed_ha = numeric()
    ),
    grid_aez = tibble::tribble(~lon, ~lat, ~lgp, ~thermal, 0.25, 50.25, 100, 7L),
    propensity = tibble::tribble(
      ~item_cbs_code, ~zone, ~fallow_propensity,
      2511L, "semiarid", 0.8
    )
  )
  expect_equal(nrow(empty_gfw), 0L)
  expect_named(empty_gfw, c("polity_code", "item_cbs_code", "weight"))
})

# ---- Deep invariant & mechanical bug regression suite ------------------------

.mk_restricted_tbl <- function(df) {
  tag <- tibble::tibble(k = 1L, data_access = "restricted")
  whep::whep_carry_access(df, tag)
}

.mk_restricted_col <- function(df) {
  df[["data_access"]] <- rep.int("restricted", nrow(df))
  df
}

.mk_restricted_dt <- function(df) {
  tag <- tibble::tibble(k = 1L, data_access = "restricted")
  whep::whep_carry_access(data.table::as.data.table(df), tag)
}

test_that("data.table inputs match tibble bit-exact without mutating callers", {
  gc_tbl <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code,    ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, 2015L, "ESP-1800-2025", 15L,             600,         100,
    0.25, 50.25, 2015L, "ESP-1800-2025", 27L,             200,         50,
    0.75, 50.25, 2015L, "SDN-2011-2025", 15L,             400,         0
  )
  cl_tbl <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2015L, 1200,
    0.75, 50.25, 2015L, 500
  )
  mc_tbl <- tibble::tribble(
    ~lon, ~lat, ~mc_rainfed, ~mc_irrigated,
    0.25, 50.25, 1.5,         2.0,
    0.75, 50.25, 1.25,        1.0
  )
  items_tbl <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L, 2511L,
    27L, 2805L
  )

  gc_dt <- data.table::as.data.table(gc_tbl)
  cl_dt <- data.table::as.data.table(cl_tbl)
  mc_dt <- data.table::as.data.table(mc_tbl)
  items_dt <- data.table::as.data.table(items_tbl)
  gc_snap <- data.table::copy(gc_dt)
  cl_snap <- data.table::copy(cl_dt)
  mc_snap <- data.table::copy(mc_dt)

  ref_app <- whep::build_crop_land_extension(
    gc_tbl,
    cl_tbl,
    items_prod_full = items_tbl,
    method = "cropland_apportion"
  )
  got_app <- whep::build_crop_land_extension(
    gc_dt,
    cl_dt,
    items_prod_full = items_dt,
    method = "cropland_apportion"
  )
  expect_identical(got_app, ref_app)
  expect_false(inherits(got_app, "data.table"))
  expect_null(attr(got_app, ".internal.selfref"))

  ref_int <- whep::build_crop_land_extension(
    gc_tbl,
    cl_tbl,
    items_prod_full = items_tbl,
    method = "intensity_divide",
    multicropping = mc_tbl
  )
  got_int <- whep::build_crop_land_extension(
    gc_dt,
    cl_dt,
    items_prod_full = items_dt,
    method = "intensity_divide",
    multicropping = mc_dt
  )
  expect_identical(got_int, ref_int)
  expect_false(inherits(got_int, "data.table"))
  expect_null(attr(got_int, ".internal.selfref"))

  expect_identical(gc_dt, gc_snap)
  expect_identical(cl_dt, cl_snap)
  expect_identical(mc_dt, mc_snap)

  fw_gc <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~rainfed_ha,
    0.25, 50.25, "ARM-1991-2025", 2511L,          100,
    0.75, 50.25, "ARM-1991-2025", 2511L,          200
  )
  aez_tbl <- tibble::tribble(
    ~lon, ~lat, ~lgp, ~thermal,
    0.25, 50.25, 60,   7L,
    0.75, 50.25, 320,  7L
  )
  prop_tbl <- tibble::tribble(
    ~item_cbs_code, ~zone,   ~fallow_propensity,
    2511L,          "arid",  1.0,
    2511L,          "humid", 0.05
  )
  fw_gc_dt <- data.table::as.data.table(fw_gc)
  aez_dt <- data.table::as.data.table(aez_tbl)
  prop_dt <- data.table::as.data.table(prop_tbl)
  ref_gfw <- whep::gridded_fallow_weights(fw_gc, aez_tbl, prop_tbl)
  got_gfw <- whep::gridded_fallow_weights(fw_gc_dt, aez_dt, prop_dt)
  expect_identical(got_gfw, ref_gfw)
  expect_false(inherits(got_gfw, "data.table"))
  expect_null(attr(got_gfw, ".internal.selfref"))

  # .cropgrids_to_polity_area and .read_grid_aez must not leak .internal.selfref.
  cg_pol_norm <- whep:::.cropgrids_to_polity_area(tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "ARM-1991-2025", 2511L,          90,           100
  ))
  expect_null(attr(cg_pol_norm, ".internal.selfref"))

  aez_from_dt <- testthat::with_mocked_bindings(
    whep:::.read_grid_aez(),
    whep_read_file = function(...) aez_dt,
    .package = "whep"
  )
  expect_null(attr(aez_from_dt, ".internal.selfref"))
})

test_that("duplicate lookup keys abort instead of doubling area or exploding", {
  gc_tbl <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code,    ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, 2000L, "ARM-1991-2025", 15L,             600,         0
  )
  cl_ok <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 1000
  )
  cl_dup <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 1000,
    0.25, 50.25, 2000L, 1000
  )
  mc_dup <- tibble::tribble(
    ~lon, ~lat, ~mc_rainfed, ~mc_irrigated,
    0.25, 50.25, 2,           1,
    0.25, 50.25, 2,           1
  )
  items_ok <- tibble::tribble(~item_prod_code, ~item_cbs_code, 15L, 2511L)
  items_ambig <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L, 2511L,
    15L, 2513L
  )
  items_repeat <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L, 2511L,
    15L, 2511L
  )

  expect_error(
    whep::build_crop_land_extension(gc_tbl, cl_dup, items_prod_full = items_ok),
    class = "whep_crop_land_duplicate_key"
  )
  expect_error(
    whep::build_crop_land_extension(
      gc_tbl,
      cl_ok,
      items_prod_full = items_ok,
      method = "intensity_divide",
      multicropping = mc_dup
    ),
    class = "whep_crop_land_duplicate_key"
  )
  expect_error(
    whep::build_crop_land_extension(
      gc_tbl,
      cl_ok,
      items_prod_full = items_ambig
    ),
    class = "whep_crop_land_duplicate_key"
  )
  # Exact duplicate crosswalk rows collapse cleanly without error or doubling.
  rep_res <- whep::build_crop_land_extension(
    gc_tbl,
    cl_ok,
    items_prod_full = items_repeat
  )
  expect_equal(rep_res$impact_u, 1000)

  # Extra non-join columns on valid multicropping do not collide.
  mc_extra <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~mc_rainfed, ~mc_irrigated,
    0.25, 50.25, "EXTRA",      2,           1
  )
  int_extra <- whep::build_crop_land_extension(
    gc_tbl,
    cl_ok,
    items_prod_full = items_ok,
    method = "intensity_divide",
    multicropping = mc_extra
  )
  expect_equal(int_extra$impact_u, 300)

  # Duplicate fallow or harvested keys in build_hayr_land_extension abort.
  harv_one <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~harvested_ha,
    2000L, "ARM-1991-2025", 2511L,          120
  )
  harv_dup <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~harvested_ha,
    2000L, "ARM-1991-2025", 2511L,          100,
    2000L, "ARM-1991-2025", 2511L,          200
  )
  seas_one <- tibble::tribble(~item_cbs_code, ~season_months, 2511L, 6)
  fal_dup <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~fallow_ha,
    2000L, "ARM-1991-2025", 2511L,          10,
    2000L, "ARM-1991-2025", 2511L,          20
  )
  expect_error(
    whep::build_hayr_land_extension(harv_one, fal_dup, seas_one),
    class = "whep_crop_land_duplicate_key"
  )
  expect_error(
    whep::build_hayr_land_extension(
      harv_dup,
      season = seas_one,
      base = "cropgrids"
    ),
    class = "whep_crop_land_duplicate_key"
  )

  # Duplicate fallow_total or alloc_weight keys in attribute_fallow_to_crops.
  cg_one <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "ARM-1991-2025", 2511L,          500,          500
  )
  ft_dup <- tibble::tribble(
    ~polity_code,    ~fallow_ha,
    "ARM-1991-2025", 100,
    "ARM-1991-2025", 50
  )
  wt_ok <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~weight,
    "ARM-1991-2025", 2511L,          1
  )
  wt_dup <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~weight,
    "ARM-1991-2025", 2511L,          1,
    "ARM-1991-2025", 2511L,          2
  )
  ft_ok <- tibble::tribble(~polity_code, ~fallow_ha, "ARM-1991-2025", 100)
  expect_error(
    whep::attribute_fallow_to_crops(cg_one, ft_dup, wt_ok),
    class = "whep_crop_land_duplicate_key"
  )
  expect_error(
    whep::attribute_fallow_to_crops(cg_one, ft_ok, wt_dup),
    class = "whep_crop_land_duplicate_key"
  )

  # Duplicate grid_aez or propensity keys in gridded_fallow_weights.
  fw_gc <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~rainfed_ha, ~zone,
    0.25, 50.25, "ARM-1991-2025", 2511L,          100,         "extra"
  )
  aez_dup <- tibble::tribble(
    ~lon, ~lat, ~lgp, ~thermal,
    0.25, 50.25, 60,   7L,
    0.25, 50.25, 60,   7L
  )
  aez_ok <- tibble::tribble(~lon, ~lat, ~lgp, ~thermal, 0.25, 50.25, 60, 7L)
  prop_ok <- tibble::tribble(
    ~item_cbs_code, ~zone,  ~fallow_propensity,
    2511L,          "arid", 0.8
  )
  prop_dup <- tibble::tribble(
    ~item_cbs_code, ~zone,  ~fallow_propensity,
    2511L,          "arid", 0.8,
    2511L,          "arid", 0.4
  )
  expect_error(
    whep::gridded_fallow_weights(fw_gc, aez_dup, prop_ok),
    class = "whep_crop_land_duplicate_key"
  )
  expect_error(
    whep::gridded_fallow_weights(fw_gc, aez_ok, prop_dup),
    class = "whep_crop_land_duplicate_key"
  )
  # Extra `zone` column on valid gridded_crops does not interfere.
  gfw_extra <- whep::gridded_fallow_weights(fw_gc, aez_ok, prop_ok)
  expect_equal(gfw_extra$weight, 80)
})

test_that("NA keys never match NA keys across crop land extension lookups", {
  # 1. .fep_lookup_2key never matches NA in key 1 or key 2.
  lut_res <- whep:::.fep_lookup_2key(
    c("A", NA_character_, "A"),
    c(1L, 1L, NA_integer_),
    c("A", NA_character_, "A"),
    c(1L, 1L, NA_integer_),
    c(0.8, 0.5, 0.3)
  )
  expect_equal(lut_res, c(0.8, NA_real_, NA_real_))

  # 2. Unresolved polity (reporting area_code = NA) never matches area_code NA.
  harv_unk <- tibble::tribble(
    ~year, ~polity_code,     ~item_cbs_code, ~harvested_ha,
    2000L, "UNKNOWN-POLITY", 2511L,          1000
  )
  cg_na_area <- tibble::tribble(
    ~area_code,  ~item_cbs_code, ~physical_ha, ~harvested_ha,
    NA_integer_, 2511L,          500,          1000,
    33L,         2511L,          900,          1000
  )
  cg_res <- whep::build_cropgrids_land_extension(harv_unk, cg_na_area)
  # Must use global ratio (500 + 900) / (1000 + 1000) = 0.7, not NA row's 0.5.
  expect_equal(cg_res$impact_u, 700)

  # 3. attribute_fallow_to_crops never matches NA polity to NA polity.
  cg_na_pol <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "ARM-1991-2025", 2511L,          500,          500,
    NA_character_,   2511L,          100,          100
  )
  ft_na_pol <- tibble::tribble(
    ~polity_code,    ~fallow_ha,
    "ARM-1991-2025", 200,
    NA_character_,   999
  )
  wt_na_pol <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~weight,
    "ARM-1991-2025", 2511L,          1,
    NA_character_,   2511L,          1
  )
  fal_res <- whep::attribute_fallow_to_crops(cg_na_pol, ft_na_pol, wt_na_pol)
  expect_equal(fal_res$physical_ha[is.na(fal_res$polity_code)], 100)
  expect_equal(
    fal_res$physical_ha[!is.na(fal_res$polity_code)],
    700
  )

  # 4. build_crop_land_extension never matches NA cells or pools distinct NA rows.
  gc_na_cell <- tibble::tribble(
    ~lon,     ~lat,  ~year, ~polity_code,    ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    NA_real_, 50.25, 2000L, "ARM-1991-2025", 15L,             600,         0,
    NA_real_, 50.25, 2000L, "ESP-1800-2025", 15L,             400,         0
  )
  cl_na_cell <- tibble::tribble(
    ~lon,     ~lat,  ~year, ~cropland_ha,
    NA_real_, 50.25, 2000L, 9999
  )
  mc_na_cell <- tibble::tribble(
    ~lon,     ~lat,  ~mc_rainfed, ~mc_irrigated,
    NA_real_, 50.25, 4,           4
  )
  items_15 <- tibble::tribble(~item_prod_code, ~item_cbs_code, 15L, 2511L)
  app_na <- whep::build_crop_land_extension(
    gc_na_cell,
    cl_na_cell,
    items_prod_full = items_15
  )
  expect_equal(app_na$impact_u[app_na$polity_code == "ARM-1991-2025"], 600)
  expect_equal(app_na$impact_u[app_na$polity_code == "ESP-1800-2025"], 400)

  int_na <- whep::build_crop_land_extension(
    gc_na_cell,
    cl_na_cell,
    items_prod_full = items_15,
    method = "intensity_divide",
    multicropping = mc_na_cell
  )
  expect_equal(int_na$impact_u[int_na$polity_code == "ARM-1991-2025"], 600)
  expect_equal(int_na$impact_u[int_na$polity_code == "ESP-1800-2025"], 400)

  # 5. build_hayr_land_extension rejects NA item_cbs_code in season and never
  # matches NA keys in fallow.
  harv_na_it <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~harvested_ha,
    2000L, "ARM-1991-2025", 2511L,          100,
    2000L, "ARM-1991-2025", NA_integer_,    120
  )
  seas_na <- tibble::tribble(
    ~item_cbs_code, ~season_months,
    NA_integer_,    2,
    2511L,          8
  )
  expect_error(
    whep::build_hayr_land_extension(
      harv_na_it,
      season = seas_na,
      base = "cropgrids"
    ),
    class = "whep_crop_land_invalid_input"
  )
  fal_na <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~fallow_ha,
    2000L, "ARM-1991-2025", 2511L,          15,
    2000L, "ARM-1991-2025", NA_integer_,    999
  )
  seas_ok <- tibble::tribble(~item_cbs_code, ~season_months, 2511L, 6)
  hayr_na <- suppressWarnings(
    whep::build_hayr_land_extension(harv_na_it, fal_na, seas_ok)
  )
  # NA item row gets growing occupation 120 * 6 / 12 = 60, NOT + 999 fallow.
  expect_equal(hayr_na$impact_u[is.na(hayr_na$item_cbs_code)], 60)

  # 6. gridded_fallow_weights never matches NA (lon, lat) to NA (lon, lat).
  fw_na <- tibble::tribble(
    ~lon,     ~lat,  ~polity_code,    ~item_cbs_code, ~rainfed_ha,
    0.25,     50.25, "ARM-1991-2025", 2511L,          100,
    NA_real_, 50.25, "ARM-1991-2025", 2511L,          100
  )
  aez_na <- tibble::tribble(
    ~lon,     ~lat,  ~lgp, ~thermal,
    0.25,     50.25, 60,   7L,
    NA_real_, 50.25, 60,   7L
  )
  prop_z <- tibble::tribble(
    ~item_cbs_code, ~zone,      ~fallow_propensity,
    2511L,          "arid",     1.0,
    2511L,          "subhumid", 0.2
  )
  expect_warning(
    gfw_na <- whep::gridded_fallow_weights(fw_na, aez_na, prop_z),
    class = "whep_assumed_aez_zone"
  )
  expect_equal(gfw_na$weight, 100 * 1.0 + 100 * 0.2)
})

test_that("restricted provenance is preserved across all crop land extension paths", {
  # 1. .cropgrids_to_polity_area preserves all 3 restricted representations.
  cg_base <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "ARM-1991-2025", 2511L,          90,           100
  )
  expect_identical(
    whep::whep_data_access(
      whep:::.cropgrids_to_polity_area(.mk_restricted_tbl(cg_base))
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      whep:::.cropgrids_to_polity_area(.mk_restricted_col(cg_base))
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      whep:::.cropgrids_to_polity_area(.mk_restricted_dt(cg_base))
    ),
    "restricted"
  )

  # 2. build_cropgrids_land_extension and build_hayr_land_extension carry
  # restricted provenance from restricted CROPGRIDS pins on public harvested.
  harv_pub <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~harvested_ha,
    2000L, "ARM-1991-2025", 2511L,          100
  )
  seas_pub <- tibble::tribble(~item_cbs_code, ~season_months, 2511L, 6)
  res_pin <- testthat::with_mocked_bindings(
    list(
      cg = whep::build_cropgrids_land_extension(harv_pub, source = "cropgrids"),
      hayr = whep::build_hayr_land_extension(
        harv_pub,
        season = seas_pub,
        base = "cropgrids_fallow"
      )
    ),
    whep_read_file = function(alias, ...) {
      phys <- if (alias == "cropgrids-fallow-land") 110 else 90
      .mk_restricted_tbl(tibble::tribble(
        ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
        "ARM-1991-2025", 2511L,          phys,         100
      ))
    },
    .package = "whep"
  )
  expect_identical(whep::whep_data_access(res_pin$cg), "restricted")
  expect_identical(whep::whep_data_access(res_pin$hayr), "restricted")

  # 3. build_hayr_land_extension preserves unmarked data_access = 'restricted'
  # on season, and .hayr_attributed_fallow preserves restricted on 2nd join arg
  # and base = 'cropgrids'.
  hayr_seas_r <- whep::build_hayr_land_extension(
    harv_pub,
    season = .mk_restricted_col(seas_pub),
    base = "cropgrids"
  )
  expect_identical(whep::whep_data_access(hayr_seas_r), "restricted")

  af_base_r <- whep:::.hayr_attributed_fallow(
    .mk_restricted_col(harv_pub),
    "cropgrids"
  )
  expect_identical(whep::whep_data_access(af_base_r), "restricted")

  af_second_r <- testthat::with_mocked_bindings(
    whep:::.hayr_attributed_fallow(harv_pub, "cropgrids_fallow"),
    build_cropgrids_land_extension = function(harvested, source) {
      val <- if (source == "cropgrids_fallow") 110 else 90
      tbl <- tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~impact_u, ~method_land,
        2000L, "ARM-1991-2025", 2511L,          val,       source
      )
      if (source == "cropgrids_fallow") .mk_restricted_tbl(tbl) else tbl
    },
    .package = "whep"
  )
  expect_identical(whep::whep_data_access(af_second_r), "restricted")

  # 4. .augment_missing_crop_patterns preserves restricted country_areas.
  cp_pub <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L,             0.5
  )
  ca_miss_r <- .mk_restricted_tbl(tibble::tribble(~item_prod_code, 15L, 27L))
  ca_none_r <- .mk_restricted_tbl(tibble::tribble(~item_prod_code, 15L))
  expect_identical(
    whep::whep_data_access(
      suppressMessages(whep:::.augment_missing_crop_patterns(cp_pub, ca_miss_r))
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      whep:::.augment_missing_crop_patterns(cp_pub, ca_none_r)
    ),
    "restricted"
  )

  # 5. get_crop_land_extension preserves restricted provenance from all inputs.
  gc_one <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code,    ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, 2000L, "ARM-1991-2025", 15L,             600,         0
  )
  cl_one <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2000L, 1000
  )
  gcle_r <- testthat::with_mocked_bindings(
    whep::get_crop_land_extension(fill_missing_patterns = FALSE),
    .load_landuse_inputs = function(input_dir, config) {
      list(
        country_areas = .mk_restricted_tbl(tibble::tribble(~item_prod_code, 15L)),
        crop_patterns = cp_pub,
        gridded_cropland = cl_one,
        country_grid = tibble::tribble(
          ~lon, ~lat, ~polity_code,
          0.25, 50.25, "ARM-1991-2025"
        ),
        multicropping = NULL,
        type_cropland = NULL,
        type_mapping = NULL
      )
    },
    build_gridded_landuse = function(...) gc_one,
    .package = "whep"
  )
  expect_identical(whep::whep_data_access(gcle_r), "restricted")
})

test_that("Inf, NaN, and invalid negative numeric values fail cleanly without NaN or corruption", {
  # 1. gridded_fallow_weights: Inf * 0 crash, negative rainfed/propensity, char rainfed.
  aez_one <- tibble::tribble(~lon, ~lat, ~lgp, ~thermal, 0.25, 50.25, 60, 7L)
  prop_zero <- tibble::tribble(
    ~item_cbs_code, ~zone,      ~fallow_propensity,
    2511L,          "arid",     0,
    2511L,          "subhumid", 0.2
  )
  prop_neg <- tibble::tribble(
    ~item_cbs_code, ~zone,  ~fallow_propensity,
    2511L,          "arid", -0.5
  )
  prop_inf <- tibble::tribble(
    ~item_cbs_code, ~zone,  ~fallow_propensity,
    2511L,          "arid", Inf
  )
  fw_inf <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~rainfed_ha,
    0.25, 50.25, "ARM-1991-2025", 2511L,          Inf
  )
  fw_neg <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~rainfed_ha,
    0.25, 50.25, "ARM-1991-2025", 2511L,          -100
  )
  fw_ok <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~rainfed_ha,
    0.25, 50.25, "ARM-1991-2025", 2511L,          100
  )
  expect_error(
    whep::gridded_fallow_weights(fw_inf, aez_one, prop_zero),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::gridded_fallow_weights(fw_neg, aez_one, prop_zero),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::gridded_fallow_weights(fw_ok, aez_one, prop_neg),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::gridded_fallow_weights(fw_ok, aez_one, prop_inf),
    class = "whep_crop_land_invalid_input"
  )
  # Character-encoded numeric rainfed_ha does not crash the unclassified warning.
  fw_chr <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(50.25, 50.25),
    polity_code = c("ARM-1991-2025", "ARM-1991-2025"),
    item_cbs_code = c(2511L, 2511L),
    rainfed_ha = c("100", "40")
  )
  expect_warning(
    gfw_chr <- whep::gridded_fallow_weights(fw_chr, aez_one, prop_zero),
    class = "whep_assumed_aez_zone"
  )
  expect_equal(gfw_chr$weight, 40 * 0.2)

  # 2. .aez_zone maps Inf / -Inf / NaN / NA to NA_character_.
  expect_identical(
    whep:::.aez_zone(c(Inf, -Inf, NaN, NA_real_, 60), rep.int(2L, 5L)),
    c(NA_character_, NA_character_, NA_character_, NA_character_, "arid")
  )

  # 3. attribute_fallow_to_crops rejects negative/Inf weights and fallow_ha,
  # and returns double physical_ha / harvested_ha consistently for integer input.
  cg_pair <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "ARM-1991-2025", 2511L,          500,          500,
    "ARM-1991-2025", 2807L,          400,          400
  )
  ft_ok <- tibble::tribble(~polity_code, ~fallow_ha, "ARM-1991-2025", 200)
  wt_ok <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~weight,
    "ARM-1991-2025", 2511L,          1,
    "ARM-1991-2025", 2807L,          0
  )
  expect_error(
    whep::attribute_fallow_to_crops(
      cg_pair,
      ft_ok,
      tibble::tribble(
        ~polity_code,    ~item_cbs_code, ~weight,
        "ARM-1991-2025", 2511L,          -1,
        "ARM-1991-2025", 2807L,          2
      )
    ),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::attribute_fallow_to_crops(
      cg_pair,
      ft_ok,
      tibble::tribble(
        ~polity_code,    ~item_cbs_code, ~weight,
        "ARM-1991-2025", 2511L,          Inf,
        "ARM-1991-2025", 2807L,          1
      )
    ),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::attribute_fallow_to_crops(
      cg_pair,
      tibble::tribble(~polity_code, ~fallow_ha, "ARM-1991-2025", Inf),
      wt_ok
    ),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::attribute_fallow_to_crops(
      cg_pair,
      tibble::tribble(~polity_code, ~fallow_ha, "ARM-1991-2025", -100),
      wt_ok
    ),
    class = "whep_crop_land_invalid_input"
  )
  int_af <- whep::attribute_fallow_to_crops(
    tibble::tibble(
      polity_code = "ARM-1991-2025",
      item_cbs_code = 2511L,
      physical_ha = 500L,
      harvested_ha = 500L
    ),
    tibble::tibble(polity_code = "ARM-1991-2025", fallow_ha = 100L),
    tibble::tibble(
      polity_code = "ARM-1991-2025",
      item_cbs_code = 2511L,
      weight = 1L
    )
  )
  expect_true(is.double(int_af$physical_ha))
  expect_true(is.double(int_af$harvested_ha))

  # 4. build_crop_land_extension rejects Inf and negative crop areas, Inf cropland/mc.
  cl_ok <- tibble::tribble(~lon, ~lat, ~year, ~cropland_ha, 0.25, 50.25, 2000L, 1000)
  mc_ok <- tibble::tribble(~lon, ~lat, ~mc_rainfed, ~mc_irrigated, 0.25, 50.25, 2, 1)
  it_ok <- tibble::tribble(~item_prod_code, ~item_cbs_code, 15L, 2511L, 27L, 2805L)
  expect_error(
    whep::build_crop_land_extension(
      tibble::tribble(
        ~lon, ~lat, ~year, ~polity_code, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
        0.25, 50.25, 2000L, "ARM-1991-2025", 15L, Inf, -Inf
      ),
      cl_ok,
      items_prod_full = it_ok
    ),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::build_crop_land_extension(
      tibble::tribble(
        ~lon, ~lat, ~year, ~polity_code, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
        0.25, 50.25, 2000L, "ARM-1991-2025", 15L, Inf, 0,
        0.25, 50.25, 2000L, "ARM-1991-2025", 27L, 200, 0
      ),
      cl_ok,
      items_prod_full = it_ok
    ),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::build_crop_land_extension(
      tibble::tribble(
        ~lon, ~lat, ~year, ~polity_code, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
        0.25, 50.25, 2000L, "ARM-1991-2025", 15L, -200, 0
      ),
      cl_ok,
      items_prod_full = it_ok,
      method = "intensity_divide",
      multicropping = mc_ok
    ),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::build_crop_land_extension(
      tibble::tribble(
        ~lon, ~lat, ~year, ~polity_code, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
        0.25, 50.25, 2000L, "ARM-1991-2025", 15L, 500, 0
      ),
      tibble::tribble(~lon, ~lat, ~year, ~cropland_ha, 0.25, 50.25, 2000L, Inf),
      items_prod_full = it_ok
    ),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::build_crop_land_extension(
      tibble::tribble(
        ~lon, ~lat, ~year, ~polity_code, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
        0.25, 50.25, 2000L, "ARM-1991-2025", 15L, 500, 0
      ),
      cl_ok,
      items_prod_full = it_ok,
      method = "intensity_divide",
      multicropping = tibble::tribble(
        ~lon, ~lat, ~mc_rainfed, ~mc_irrigated,
        0.25, 50.25, Inf, 1
      )
    ),
    class = "whep_crop_land_invalid_input"
  )

  # 5. build_cropgrids_land_extension: 100/0 global and per-polity divide-by-zero,
  # unvalidated max_ratio / min_cropgrids_ha, Inf harvested_ha, negative physical_ha.
  harv_1k <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~harvested_ha,
    2000L, "ESP-1800-2025", 2511L,          1000
  )
  cg_div0 <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "CAN-1949-2025", 2511L,          100,          0
  )
  expect_warning(
    res_div0_glob <- whep::build_cropgrids_land_extension(harv_1k, cg_div0),
    "absent from"
  )
  expect_equal(res_div0_glob$impact_u, 1000)

  cg_div0_pol <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "ESP-1800-2025", 2511L,          100,          0
  )
  expect_warning(
    res_div0_pol <- whep::build_cropgrids_land_extension(
      harv_1k,
      cg_div0_pol,
      min_cropgrids_ha = 0
    ),
    "absent from"
  )
  expect_equal(res_div0_pol$impact_u, 1000)

  cg_ok <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "ESP-1800-2025", 2511L,          900,          1000
  )
  expect_error(
    whep::build_cropgrids_land_extension(harv_1k, cg_ok, max_ratio = NA_real_),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::build_cropgrids_land_extension(harv_1k, cg_ok, max_ratio = 0),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::build_cropgrids_land_extension(
      harv_1k,
      cg_ok,
      min_cropgrids_ha = NA_real_
    ),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::build_cropgrids_land_extension(harv_1k, cg_ok, min_cropgrids_ha = -5),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::build_cropgrids_land_extension(
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~harvested_ha,
        2000L, "ESP-1800-2025", 2511L,          Inf
      ),
      cg_ok
    ),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::build_cropgrids_land_extension(
      harv_1k,
      tibble::tribble(
        ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
        "ESP-1800-2025", 2511L,          -500,         1000
      )
    ),
    class = "whep_crop_land_invalid_input"
  )

  # 6. build_hayr_land_extension rejects Inf season_months, Inf harvested_ha,
  # and negative/Inf fallow_ha.
  harv_h <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~harvested_ha,
    2000L, "ARM-1991-2025", 2511L,          100
  )
  seas_ok <- tibble::tribble(~item_cbs_code, ~season_months, 2511L, 6)
  expect_error(
    whep::build_hayr_land_extension(
      harv_h,
      season = tibble::tribble(
        ~item_cbs_code, ~season_months,
        2511L,          Inf,
        2513L,          6,
        2514L,          6
      ),
      base = "cropgrids"
    ),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::build_hayr_land_extension(
      tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~harvested_ha,
        2000L, "ARM-1991-2025", 2511L,          Inf
      ),
      season = seas_ok,
      base = "cropgrids"
    ),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::build_hayr_land_extension(
      harv_h,
      fallow = tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~fallow_ha,
        2000L, "ARM-1991-2025", 2511L,          -20
      ),
      season = seas_ok,
      base = "cropgrids"
    ),
    class = "whep_crop_land_invalid_input"
  )
})

test_that("input_dir validation, harvested_area_by_cbs schema/overflow, NA patterns, and char codes are hardened", {
  # 1. get_crop_land_extension validates input_dir cleanly.
  expect_error(
    whep::get_crop_land_extension(input_dir = character(0)),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::get_crop_land_extension(input_dir = c("/tmp/a", "/tmp/b")),
    class = "whep_crop_land_invalid_input"
  )
  expect_error(
    whep::get_crop_land_extension(input_dir = 123),
    class = "whep_crop_land_invalid_input"
  )

  # 2. .harvested_area_by_cbs validates required columns and avoids integer overflow.
  expect_error(
    whep:::.harvested_area_by_cbs(tibble::tribble(
      ~year, ~polity_code,    ~unit, ~value,
      2000L, "ARM-1991-2025", "ha",  100
    )),
    class = "whep_error_schema_violation"
  )
  pp_big <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2000L, "ARM-1991-2025", 2511L,          "ha",  2000000000L,
    2000L, "ARM-1991-2025", 2511L,          "ha",  2000000000L
  )
  expect_no_warning(
    big_res <- whep:::.harvested_area_by_cbs(pp_big)
  )
  expect_equal(big_res$harvested_ha, 4e9)
  expect_true(is.double(big_res$harvested_ha))

  # 3. .augment_missing_crop_patterns skips NA item_prod_code and returns tibble.
  cp_dt <- data.table::data.table(
    lon = 0.25,
    lat = 50.25,
    item_prod_code = 15L,
    harvest_fraction = 0.5
  )
  ca_na <- tibble::tribble(~item_prod_code, 15L, NA_integer_)
  aug_na <- whep:::.augment_missing_crop_patterns(cp_dt, ca_na)
  expect_equal(nrow(aug_na), 1L)
  expect_false(anyNA(aug_na$item_prod_code))
  expect_false(inherits(aug_na, "data.table"))

  # 4. .aggregate_crop_land_to_cbs handles non-numeric character item_prod_code
  # quietly (only the unmapped-land warning, no raw coercion warning).
  gc_chr <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code,    ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, 2000L, "ARM-1991-2025", "15",            600,         0,
    0.25, 50.25, 2000L, "ARM-1991-2025", "bad",           100,         0
  )
  cl_one <- tibble::tribble(~lon, ~lat, ~year, ~cropland_ha, 0.25, 50.25, 2000L, 700)
  it_one <- tibble::tribble(~item_prod_code, ~item_cbs_code, 15L, 2511L)
  w_env <- new.env(parent = emptyenv())
  w_env$msgs <- character()
  res_chr <- withCallingHandlers(
    whep::build_crop_land_extension(gc_chr, cl_one, items_prod_full = it_one),
    warning = function(w) {
      w_env$msgs <- c(w_env$msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_equal(res_chr$impact_u, 600)
  expect_length(w_env$msgs, 1L)
  expect_match(w_env$msgs, "item_cbs_code")
})

test_that("crop land extension mathematical invariants hold offline", {
  # 1. Cropland conservation, scale invariance, and row-order invariance.
  gc <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code,    ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, 2010L, "ESP-1800-2025", 15L,             300,         100,
    0.25, 50.25, 2010L, "ESP-1800-2025", 27L,             150,         50,
    0.25, 50.25, 2010L, "SDN-2011-2025", 15L,             200,         0,
    0.75, 50.25, 2010L, "SDN-2011-2025", 27L,             450,         50,
    1.25, 50.25, 2010L, "SSD-2011-2025", 15L,             250,         0
  )
  cl <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 50.25, 2010L, 1200,
    0.75, 50.25, 2010L, 600,
    1.25, 50.25, 2010L, 0 # zero cropland falls back to harvested (250)
  )
  items <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L, 2511L,
    27L, 2805L
  )
  ext_app <- whep::build_crop_land_extension(gc, cl, items_prod_full = items)
  expect_equal(sum(ext_app$impact_u), 1200 + 600 + 250)
  expect_false(vctrs::vec_duplicate_any(
    ext_app[c("year", "polity_code", "item_cbs_code")]
  ))

  # Scaling harvested areas by 3.7x in positive-cropland cells keeps apportion exact.
  gc_pos_cl <- gc[gc$lon != 1.25, ]
  gc_scaled <- dplyr::mutate(
    gc_pos_cl,
    rainfed_ha = .data$rainfed_ha * 3.7,
    irrigated_ha = .data$irrigated_ha * 3.7
  )
  expect_equal(
    whep::build_crop_land_extension(gc_pos_cl, cl, items_prod_full = items),
    whep::build_crop_land_extension(gc_scaled, cl, items_prod_full = items)
  )

  # Permuting input rows yields identical output.
  expect_identical(
    whep::build_crop_land_extension(
      gc[rev(seq_len(nrow(gc))), ],
      cl[rev(seq_len(nrow(cl))), ],
      items_prod_full = items[rev(seq_len(nrow(items))), ]
    ),
    ext_app
  )

  # 2. intensity_divide: mc == 1 equals harvested; higher mc reduces area.
  mc_one <- tibble::tribble(
    ~lon, ~lat, ~mc_rainfed, ~mc_irrigated,
    0.25, 50.25, 1,           1,
    0.75, 50.25, 1,           1,
    1.25, 50.25, 1,           1
  )
  mc_two <- dplyr::mutate(mc_one, mc_rainfed = 2, mc_irrigated = 2)
  ext_mc1 <- whep::build_crop_land_extension(
    gc,
    cl,
    items_prod_full = items,
    method = "intensity_divide",
    multicropping = mc_one
  )
  ext_mc2 <- whep::build_crop_land_extension(
    gc,
    cl,
    items_prod_full = items,
    method = "intensity_divide",
    multicropping = mc_two
  )
  expect_equal(sum(ext_mc1$impact_u), sum(gc$rainfed_ha + gc$irrigated_ha))
  expect_equal(ext_mc2$impact_u, ext_mc1$impact_u / 2)

  # 3. attribute_fallow_to_crops conservation, monotonicity, scale & order invariance.
  cg <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "ARM-1991-2025", 2511L,          500,          500,
    "ARM-1991-2025", 2807L,          400,          400,
    "ESP-1800-2025", 2511L,          300,          300,
    "ESP-1800-2025", 2807L,          200,          200
  )
  ft <- tibble::tribble(
    ~polity_code,    ~fallow_ha,
    "ARM-1991-2025", 240,
    "ESP-1800-2025", 100
  )
  wt <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~weight,
    "ARM-1991-2025", 2511L,          3,
    "ARM-1991-2025", 2807L,          1,
    "ESP-1800-2025", 2511L,          2,
    "ESP-1800-2025", 2807L,          3
  )
  af1 <- whep::attribute_fallow_to_crops(cg, ft, wt)
  af_scaled <- whep::attribute_fallow_to_crops(
    cg,
    ft,
    dplyr::mutate(wt, weight = .data$weight * 17.5)
  )
  af_perm <- whep::attribute_fallow_to_crops(
    cg[rev(seq_len(nrow(cg))), ],
    ft[rev(seq_len(nrow(ft))), ],
    wt[rev(seq_len(nrow(wt))), ]
  )
  expect_equal(sum(af1$physical_ha) - sum(cg$physical_ha), sum(ft$fallow_ha))
  expect_true(all(af1$physical_ha >= cg$physical_ha))
  expect_equal(af_scaled, af1)
  expect_identical(af_perm, af1)

  # 4. build_hayr_land_extension additivity: fallow minus growing == fallow_ha.
  harv <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~harvested_ha,
    2005L, "ARM-1991-2025", 2511L,          300,
    2005L, "ARM-1991-2025", 2807L,          180
  )
  fal <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~fallow_ha,
    2005L, "ARM-1991-2025", 2511L,          45,
    2005L, "ARM-1991-2025", 2807L,          15
  )
  seas <- tibble::tribble(
    ~item_cbs_code, ~season_months,
    2511L, 8,
    2807L, 5
  )
  h_grow <- whep::build_hayr_land_extension(
    harv,
    season = seas,
    base = "cropgrids"
  )
  h_full <- whep::build_hayr_land_extension(
    harv,
    fal,
    seas,
    base = "cropgrids_fallow"
  )
  expect_equal(h_full$impact_u - h_grow$impact_u, fal$fallow_ha)

  # 5. .aez_zone exact boundary classification across all 5 zones.
  expect_identical(
    whep:::.aez_zone(
      c(0, 89.9, 90, 179.9, 180, 269.9, 270, 180, 179.9, 180),
      c(7L, 2L, 7L, 2L, 7L, 7L, 7L, 3L, 3L, NA_integer_)
    ),
    c(
      "arid",
      "arid",
      "semiarid",
      "semiarid",
      "subhumid",
      "subhumid",
      "humid",
      "tropical_humid",
      "semiarid",
      "subhumid"
    )
  )

  # 6. build_cropgrids_land_extension ratio bounds, linearity, and max_ratio = Inf.
  cg_ref <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~physical_ha, ~harvested_ha,
    "ARM-1991-2025", 2511L,          2000,         1000,
    "ARM-1991-2025", 2807L,          400,          500
  )
  cg_cap <- whep::build_cropgrids_land_extension(harv, cg_ref, max_ratio = 1.5)
  cg_inf <- whep::build_cropgrids_land_extension(harv, cg_ref, max_ratio = Inf)
  expect_true(all(cg_cap$impact_u <= harv$harvested_ha * 1.5))
  expect_equal(cg_cap$impact_u, c(300 * 1.5, 180 * 0.8))
  expect_equal(cg_inf$impact_u, c(300 * 2.0, 180 * 0.8))
  cg_dbl <- whep::build_cropgrids_land_extension(
    dplyr::mutate(harv, harvested_ha = .data$harvested_ha * 2),
    cg_ref,
    max_ratio = 1.5
  )
  expect_equal(cg_dbl$impact_u, cg_cap$impact_u * 2)
})
