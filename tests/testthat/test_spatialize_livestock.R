# -- Fixtures ----------------------------------------------------------

livestock_data <- tibble::tribble(
  ~year, ~area_code, ~species_group, ~heads, ~enteric_ch4_kt,
    ~manure_n_mg,
  2000L, 1L, "cattle", 10000, 1.0, 50.0,
  2000L, 1L, "pigs", 5000, 0.0, 20.0,
  2000L, 2L, "cattle", 8000, 0.8, 40.0,
  2000L, 2L, "sheep_goats", 3000, 0.1, 5.0,
  2001L, 1L, "cattle", 10500, 1.1, 52.5,
  2001L, 2L, "cattle", 8200, 0.82, 41.0
)

gridded_pasture <- tibble::tribble(
  ~lon, ~lat, ~year, ~pasture_ha, ~rangeland_ha,
  0.25, 50.25, 2000L, 600, 200,
  0.75, 50.25, 2000L, 400, 100,
  1.25, 50.25, 2000L, 300, 300,
  0.25, 50.25, 2001L, 590, 210,
  0.75, 50.25, 2001L, 410, 90,
  1.25, 50.25, 2001L, 310, 290
)

gridded_cropland <- tibble::tribble(
  ~lon, ~lat, ~year, ~cropland_ha,
  0.25, 50.25, 2000L, 800,
  0.75, 50.25, 2000L, 500,
  1.25, 50.25, 2000L, 200,
  0.25, 50.25, 2001L, 810,
  0.75, 50.25, 2001L, 490,
  1.25, 50.25, 2001L, 210
)

country_grid <- tibble::tribble(
  ~lon, ~lat, ~area_code, ~cell_area_frac,
  0.25, 50.25, 1L, 1,
  0.75, 50.25, 1L, 1,
  1.25, 50.25, 2L, 1
)


# -- Tests -------------------------------------------------------------

test_that("years argument filters livestock inputs", {
  result <- whep::build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid,
    years = 2001L
  )
  expect_setequal(unique(result$year), 2001L)
})

test_that("years warns for missing years in livestock_data", {
  expect_warning(
    whep::build_gridded_livestock(
      livestock_data,
      gridded_pasture,
      gridded_cropland,
      country_grid,
      years = c(2001L, 1999L)
    ),
    "1999"
  )
})

test_that("build_gridded_livestock returns expected columns", {
  result <- build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid
  )
  expect_true(all(
    c(
      "year",
      "species_group",
      "lon",
      "lat",
      "heads",
      "enteric_ch4_kt",
      "manure_n_mg"
    ) %in%
      names(result)
  ))
})

test_that("heads conservation is exact", {
  result <- build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid
  )
  # Per year, total gridded heads == total input heads
  for (yr in unique(livestock_data$year)) {
    input_heads <- sum(
      livestock_data$heads[livestock_data$year == yr]
    )
    grid_heads <- sum(
      result$heads[result$year == yr]
    )
    expect_equal(grid_heads, input_heads, tolerance = 1e-6)
  }
})

test_that("enteric_ch4_kt conservation is exact", {
  result <- build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid
  )
  for (yr in unique(livestock_data$year)) {
    input_ch4 <- sum(
      livestock_data$enteric_ch4_kt[livestock_data$year == yr]
    )
    grid_ch4 <- sum(
      result$enteric_ch4_kt[result$year == yr]
    )
    expect_equal(grid_ch4, input_ch4, tolerance = 1e-6)
  }
})

test_that("grass-weighted heads conserve when NPP covers all countries", {
  # Every country's grazer cells carry a grass_npp value, so the
  # grass-productivity weighting must not drop any country: national totals
  # stay conserved. Guards the silent per-country loss that occurs when
  # grass_npp is missing for a country's grazer cells.
  grass_npp <- tibble::tribble(
    ~lon, ~lat, ~grass_npp,
    0.25, 50.25, 300,
    0.75, 50.25, 500,
    1.25, 50.25, 200
  )

  result <- build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid,
    grass_productivity = grass_npp
  )

  for (yr in unique(livestock_data$year)) {
    input_heads <- sum(livestock_data$heads[livestock_data$year == yr])
    grid_heads <- sum(result$heads[result$year == yr])
    expect_equal(grid_heads, input_heads, tolerance = 1e-6)
  }
})

test_that("grass-weighted heads fall back to area weight for cells with NA NPP", {
  # Cells missing from grass_productivity (NA after left_join) must keep their
  # area-based weight, not be zeroed out and silently dropped.
  grass_npp_partial <- tibble::tribble(
    ~lon, ~lat, ~grass_npp,
    0.25, 50.25, 300
    # 0.75 and 1.25 intentionally absent
  )

  result <- build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid,
    grass_productivity = grass_npp_partial
  )

  for (yr in unique(livestock_data$year)) {
    input_heads <- sum(livestock_data$heads[livestock_data$year == yr])
    grid_heads <- sum(result$heads[result$year == yr])
    expect_equal(grid_heads, input_heads, tolerance = 1e-6)
  }
})

test_that("cattle uses pasture proxy (not cropland)", {
  result <- build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid
  )
  cattle_2000 <- result[
    result$year == 2000L &
      result$species_group == "cattle" &
      result$lon %in% c(0.25, 0.75),
  ]
  # Country 1: two cells with pasture 800 and 500 ha

  # Share should be 800/1300 = 0.615 and 500/1300 = 0.385
  expect_equal(nrow(cattle_2000), 2L)
  shares <- cattle_2000$heads / sum(cattle_2000$heads)
  expect_equal(shares[1], 800 / 1300, tolerance = 1e-4)
  expect_equal(shares[2], 500 / 1300, tolerance = 1e-4)
})

test_that("pigs uses cropland proxy", {
  result <- build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid
  )
  pigs <- result[
    result$year == 2000L & result$species_group == "pigs",
  ]
  # Country 1 cells: cropland 800 and 500
  expect_equal(nrow(pigs), 2L)
  shares <- pigs$heads / sum(pigs$heads)
  expect_equal(shares[1], 800 / 1300, tolerance = 1e-4)
})

test_that("sheep_goats uses pasture proxy for country 2", {
  result <- build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid
  )
  sg <- result[
    result$year == 2000L & result$species_group == "sheep_goats",
  ]
  # Country 2 has only cell (1.25, 50.25) with pasture_ha + rangeland_ha
  expect_equal(nrow(sg), 1L)
  expect_equal(sg$heads, 3000)
})

test_that("multi-year output has correct year structure", {
  result <- build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid
  )
  expect_true(all(c(2000L, 2001L) %in% result$year))
})

test_that("manure_pattern modulates weights", {
  manure_pat <- tibble::tribble(
    ~lon, ~lat, ~manure_intensity,
    0.25, 50.25, 1.0,
    0.75, 50.25, 0.1,
    1.25, 50.25, 0.5
  )

  result_plain <- build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid
  )
  result_manure <- build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid,
    manure_pattern = manure_pat
  )

  # With manure pattern, cell 0.25 should get relatively more
  # (high manure intensity) vs cell 0.75 (low intensity)
  plain_c1 <- result_plain[
    result_plain$year == 2000L &
      result_plain$species_group == "cattle" &
      result_plain$lon == 0.25,
  ]$heads
  manure_c1 <- result_manure[
    result_manure$year == 2000L &
      result_manure$species_group == "cattle" &
      result_manure$lon == 0.25,
  ]$heads

  # Cell 0.25 has manure_intensity=1.0 so should get more share
  expect_true(manure_c1 > plain_c1)
})

# A supplied proxy layer keyed on another lattice (here a 0.05-degree offset)
# joins no cell. The manure pattern then has nothing to blend and the weights
# fall back to land use alone; grass productivity multiplies nothing, yet every
# grazer row still travels under "luh2_grass". Heads are conserved exactly in
# both, so no total can tell that the layer was never applied (whep#1034).
.offset_layer <- function(value_col, values) {
  tibble::tibble(lon = c(0.3, 0.8, 1.3), lat = 50.3, "{value_col}" := values)
}

.heads_conserved <- function(result) {
  all(purrr::map_lgl(unique(livestock_data$year), \(yr) {
    isTRUE(all.equal(
      sum(result$heads[result$year == yr]),
      sum(livestock_data$heads[livestock_data$year == yr])
    ))
  }))
}

.unguarded_livestock <- function(...) {
  testthat::with_mocked_bindings(
    build_gridded_livestock(
      livestock_data,
      gridded_pasture,
      gridded_cropland,
      country_grid,
      ...
    ),
    .check_proxy_layer_joined = function(grid, ...) grid,
    .package = "whep"
  )
}

test_that("a manure pattern that joins no cell is refused", {
  pattern <- .offset_layer("manure_intensity", c(1, 0.1, 0.5))

  expect_supplied_guard(
    identity = .heads_conserved(.unguarded_livestock(manure_pattern = pattern)),
    guard = build_gridded_livestock(
      livestock_data,
      gridded_pasture,
      gridded_cropland,
      country_grid,
      manure_pattern = pattern
    )
  )
})

test_that("a grass productivity table that joins no cell is refused", {
  npp <- .offset_layer("grass_npp", c(300, 500, 200))
  unguarded <- .unguarded_livestock(grass_productivity = npp)

  expect_supplied_guard(
    identity = .heads_conserved(unguarded) &&
      "luh2_grass" %in% unguarded$method_livestock_proxy,
    guard = build_gridded_livestock(
      livestock_data,
      gridded_pasture,
      gridded_cropland,
      country_grid,
      grass_productivity = npp
    )
  )
})

test_that("a proxy layer that joins some cells is applied, not refused", {
  pattern <- tibble::tibble(lon = 0.25, lat = 50.25, manure_intensity = 1)
  npp <- tibble::tibble(lon = 0.25, lat = 50.25, grass_npp = 300)

  result <- build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid,
    manure_pattern = pattern,
    grass_productivity = npp
  )

  expect_true(.heads_conserved(result))
})

test_that("custom species_proxy is respected", {
  # Override: make cattle use cropland instead of pasture
  custom_proxy <- tibble::tribble(
    ~species_group, ~spatial_proxy,
    "cattle", "cropland",
    "pigs", "cropland",
    "sheep_goats", "pasture",
    "other", "mixed"
  )

  result <- build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid,
    species_proxy = custom_proxy
  )

  cattle_2000 <- result[
    result$year == 2000L &
      result$species_group == "cattle" &
      result$lon %in% c(0.25, 0.75),
  ]
  # Now cattle should use cropland shares: 800/1300, 500/1300
  shares <- cattle_2000$heads / sum(cattle_2000$heads)
  expect_equal(shares[1], 800 / 1300, tolerance = 1e-4)
})

test_that("an unmapped species_group aborts naming the group", {
  # Was "missing species_group falls back to pasture" (whep#1000, T15a-i):
  # the silent `"pasture"` fallback gave any unmapped group -- a typo, a new
  # FAOSTAT item, a poultry class -- a grazing distribution, with nothing in
  # the output to say so.
  ld <- tibble::tribble(
    ~year, ~area_code, ~species_group, ~heads,
    2000L, 1L, "unknown_species", 1000
  )

  expect_error(
    build_gridded_livestock(
      ld,
      gridded_pasture,
      gridded_cropland,
      country_grid
    ),
    "unknown_species"
  )
})

test_that("validation rejects missing columns", {
  bad_data <- tibble::tibble(year = 2000L, area_code = 1L)

  expect_error(
    build_gridded_livestock(
      bad_data,
      gridded_pasture,
      gridded_cropland,
      country_grid
    ),
    "species_group"
  )
})

test_that("all numeric columns are distributed", {
  ld <- tibble::tribble(
    ~year, ~area_code, ~species_group, ~heads, ~extra_val,
    2000L, 1L, "cattle", 4000, 100.0
  )
  result <- build_gridded_livestock(
    ld,
    gridded_pasture,
    gridded_cropland,
    country_grid
  )
  expect_true("extra_val" %in% names(result))
  expect_equal(sum(result$extra_val), 100.0, tolerance = 1e-6)
})

test_that("zero-heads country is handled gracefully", {
  ld <- tibble::tribble(
    ~year, ~area_code, ~species_group, ~heads,
    2000L, 1L, "cattle", 0
  )
  result <- build_gridded_livestock(
    ld,
    gridded_pasture,
    gridded_cropland,
    country_grid
  )
  # Zero heads should distribute to zero everywhere
  expect_equal(sum(result$heads), 0)
})

test_that("shared cells keep independent livestock polity compartments", {
  ld <- tibble::tribble(
    ~year, ~area_code, ~species_group, ~heads, ~manure_n_mg,
    2000L,         1L,        "pigs",    100,         10,
    2000L,         2L,        "pigs",      0,          0
  )
  pasture <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    0.25, 50.25, 2000L,           0,             0
  )
  cropland <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    0.25, 50.25, 2000L,         1000
  )
  cg <- tibble::tribble(
    ~polycell_id, ~lon,  ~lat, ~area_code, ~cell_area_frac,
    "a",         0.25, 50.25,         1L,             0.4,
    "b",         0.25, 50.25,         2L,             0.6
  )

  result <- whep::build_gridded_livestock(
    ld,
    pasture,
    cropland,
    cg
  )

  totals <- result |>
    dplyr::summarise(
      heads = sum(heads),
      manure_n_mg = sum(manure_n_mg),
      .by = area_code
    ) |>
    dplyr::arrange(area_code)

  expect_equal(totals$heads, c(100, 0), tolerance = 1e-6)
  expect_equal(totals$manure_n_mg, c(10, 0), tolerance = 1e-6)
  expect_setequal(result$polycell_id, c("a", "b"))
})

# S-A6 -- the pig case ----------------------------------------------------------
#
# The existing shared-cell test above uses 100 head against 0, which any
# implementation passes once the neighbour is empty. This one is deliberately
# non-degenerate: two polycells per shared cell, unequal shares (10/90),
# national herds differing 100-fold and both non-zero, and each polity also
# holding a cell alone so its share denominator is testable.
.sa6_livestock_fixture <- function(heads_1 = 1000, heads_2 = 10) {
  list(
    livestock_data = tibble::tribble(
      ~year, ~area_code, ~species_group, ~heads, ~manure_n_mg,
      2000L,         1L,         "pigs", heads_1,   heads_1 / 10,
      2000L,         2L,         "pigs", heads_2,   heads_2 / 10
    ),
    gridded_pasture = tibble::tribble(
      ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
      0.25, 50.25, 2000L,            0,             0,
      0.75, 50.25, 2000L,            0,             0,
      1.25, 50.25, 2000L,            0,             0
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      0.25, 50.25, 2000L,         1000,
      0.75, 50.25, 2000L,         1000,
      1.25, 50.25, 2000L,         1000
    ),
    country_grid = tibble::tribble(
      ~polycell_id,  ~lon,  ~lat, ~area_code, ~cell_area_frac,
      "shared-1",   0.25, 50.25,         1L,             0.1,
      "shared-2",   0.25, 50.25,         2L,             0.9,
      "own-1",      0.75, 50.25,         1L,             1.0,
      "own-2",      1.25, 50.25,         2L,             1.0
    )
  )
}

test_that("a shared cell delivers only the herd its own polycell carries", {
  result <- do.call(whep::build_gridded_livestock, .sa6_livestock_fixture())

  expect_setequal(
    result$polycell_id,
    c("shared-1", "shared-2", "own-1", "own-2")
  )
  totals <- result |>
    dplyr::summarise(heads = sum(heads), .by = area_code) |>
    dplyr::arrange(area_code)
  expect_equal(totals$heads, c(1000, 10), tolerance = 1e-9)

  # Weights are per polity: polity 1 holds 1000 * 0.1 in the shared cell
  # against 1000 in its own; polity 2 holds 1000 * 0.9 against 1000.
  by_pc <- stats::setNames(result$heads, result$polycell_id)
  expect_equal(unname(by_pc[["shared-1"]]), 1000 * 100 / 1100, tolerance = 1e-9)
  expect_equal(unname(by_pc[["shared-2"]]), 10 * 900 / 1900, tolerance = 1e-9)

  # The discriminator: a cell-then-split scheme puts the two compartments in
  # their AREA ratio, 0.1 / 0.9. Keyed on the polycell the ratio is ~19.
  ratio <- by_pc[["shared-1"]] / by_pc[["shared-2"]]
  expect_gt(ratio, 19)
  expect_false(isTRUE(all.equal(ratio, 0.1 / 0.9)))

  # Every distributed column follows the same weights, not just `heads`.
  expect_equal(
    result$manure_n_mg,
    result$heads / 10,
    tolerance = 1e-9
  )
})

test_that("a neighbour's national herd cannot move a polycell", {
  small <- do.call(whep::build_gridded_livestock, .sa6_livestock_fixture())
  large <- do.call(
    whep::build_gridded_livestock,
    .sa6_livestock_fixture(5e7, 10)
  )
  pick <- function(x) {
    x |>
      dplyr::filter(area_code == 2L) |>
      dplyr::arrange(polycell_id) |>
      dplyr::select(polycell_id, heads, manure_n_mg)
  }
  expect_identical(pick(small), pick(large))
  expect_gt(
    sum(dplyr::filter(large, area_code == 1L)$heads),
    sum(dplyr::filter(small, area_code == 1L)$heads)
  )
})

test_that(".build_proxy_grid carries only the compartment key and weight", {
  fix <- .sa6_livestock_fixture()
  grid <- whep:::.normalize_country_grid(fix$country_grid)
  out <- whep:::.build_proxy_grid(
    "cropland",
    fix$gridded_pasture,
    fix$gridded_cropland,
    grid,
    NULL,
    NULL
  )
  expect_setequal(
    names(out),
    c("polycell_id", "area_code", "lon", "lat", "weight")
  )

  # A `country_grid` column colliding with a distributed value column would be
  # suffixed by the join in `.allocate_livestock_to_grid()` and then never
  # distributed at all. Carrying only the key makes that unreachable.
  colliding <- fix
  colliding$country_grid$heads <- 12345
  expect_equal(
    sum(do.call(whep::build_gridded_livestock, colliding)$heads),
    1010,
    tolerance = 1e-9
  )
})

test_that("country with totals but no proxy cell warns and keeps others", {
  # area_code 3 has national heads but no cell in country_grid, so it has
  # no allocatable proxy weight. It must not vanish silently: warn, and
  # still allocate the country that does have cells (area_code 1).
  ld <- tibble::tribble(
    ~year, ~area_code, ~species_group, ~heads,
    2000L,         1L,       "cattle",  10000,
    2000L,         3L,       "cattle",   7000
  )

  warnings <- testthat::capture_warnings(
    result <- build_gridded_livestock(
      ld,
      gridded_pasture,
      gridded_cropland,
      country_grid
    )
  )
  expect_match(warnings, "no proxy grid cell", all = FALSE)
  # The grid has no cell for area 3 at all, so the per-call guard fires too.
  expect_match(warnings, "no cell in", all = FALSE)

  # Country 1 is fully allocated; country 3 (no cell) is not silently mixed in
  expect_equal(sum(result$heads), 10000, tolerance = 1e-6)
})

test_that("no-proxy-cell warning survives several area codes", {
  # Two cell-less countries, not one. `area_code` is integer and cli's
  # make_quantity() aborts on a numeric quantity of length > 1, so a plural
  # marker reading the code vector made this warning a hard error whenever
  # more than one country was unallocatable.
  ld <- tibble::tribble(
    ~year, ~area_code, ~species_group, ~heads,
    2000L,         1L,       "cattle",  10000,
    2000L,         3L,       "cattle",   7000,
    2000L,         4L,       "cattle",   2000
  )

  warnings <- testthat::capture_warnings(
    result <- build_gridded_livestock(
      ld,
      gridded_pasture,
      gridded_cropland,
      country_grid
    )
  )
  expect_match(
    warnings,
    "no proxy grid cell[\\s\\S]*2 area_codes",
    all = FALSE,
    perl = TRUE
  )

  expect_equal(sum(result$heads), 10000, tolerance = 1e-6)
})

test_that(".build_proxy_grid weights grazer cells by grass productivity", {
  pasture <- tibble::tibble(
    lon = c(0.25, 1.25),
    lat = 0.25,
    year = 2000L,
    pasture_ha = 100,
    rangeland_ha = 0
  )
  cg <- tibble::tibble(
    lon = c(0.25, 1.25),
    lat = 0.25,
    area_code = 1L,
    cell_area_frac = 1
  )
  gp <- tibble::tibble(lon = c(0.25, 1.25), lat = 0.25, grass_npp = c(1, 3))
  base <- whep:::.build_proxy_grid("pasture", pasture, NULL, cg, NULL, NULL)
  prod <- whep:::.build_proxy_grid("pasture", pasture, NULL, cg, NULL, gp)
  expect_equal(base$weight[base$lon == 0.25], base$weight[base$lon == 1.25])
  expect_equal(
    prod$weight[prod$lon == 1.25] / prod$weight[prod$lon == 0.25],
    3,
    tolerance = 1e-9
  )
})

test_that(".build_proxy_grid leaves cropland proxy unaffected by grass productivity", {
  cropland <- tibble::tibble(
    lon = c(0.25, 1.25),
    lat = 0.25,
    year = 2000L,
    cropland_ha = 100
  )
  cg <- tibble::tibble(
    lon = c(0.25, 1.25),
    lat = 0.25,
    area_code = 1L,
    cell_area_frac = 1
  )
  gp <- tibble::tibble(lon = c(0.25, 1.25), lat = 0.25, grass_npp = c(1, 3))
  out <- whep:::.build_proxy_grid("cropland", NULL, cropland, cg, NULL, gp)
  expect_equal(out$weight[out$lon == 0.25], out$weight[out$lon == 1.25])
})

# -- area_key ----------------------------------------------------------

# 276 Sudan and 277 South Sudan are both reporting areas of bucket 206; 68 is
# its own bucket and must come through the re-key untouched.
off_bucket_livestock <- function() {
  list(
    livestock_data = tibble::tribble(
      ~year, ~area_code, ~species_group, ~heads, ~manure_n_mg,
      2000L,       276L,       "cattle",  10000,         50.0,
      2000L,       277L,       "cattle",   4000,         20.0,
      2000L,        68L,       "cattle",   2000,         10.0
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat, ~area_code, ~cell_area_frac,
      0.25, 50.25,       276L,             1.0,
      0.75, 50.25,       276L,             0.6,
      0.75, 50.25,       277L,             0.4,
      1.25, 50.25,        68L,             1.0
    )
  )
}

test_that("build_gridded_livestock keeps unfolded Sudan codes silent", {
  fix <- off_bucket_livestock()

  expect_no_warning(
    result <- whep::build_gridded_livestock(
      fix$livestock_data,
      gridded_pasture,
      gridded_cropland,
      fix$country_grid,
      years = 2000L
    )
  )
  expect_setequal(result$area_code, c(276L, 277L, 68L))
  expect_equal(sum(result$area_code != result$polity_area_code), 0L)
  expect_false(rlang::has_name(result, "grid_area_code"))
})

test_that("build_gridded_livestock warns when a bucket lookup folds", {
  fix <- off_bucket_livestock()
  testthat::local_mocked_bindings(
    .cell_polity_bucket_lookup = function() {
      tibble::tibble(
        area_code = c(68L, 276L, 277L),
        polity_area_code = c(68L, 206L, 206L)
      )
    },
    .package = "whep"
  )

  expect_warning(
    result <- whep::build_gridded_livestock(
      fix$livestock_data,
      gridded_pasture,
      gridded_cropland,
      fix$country_grid,
      years = 2000L
    ),
    "cannot join"
  )
  expect_setequal(result$area_code, c(276L, 277L, 68L))
  expect_false(rlang::has_name(result, "grid_area_code"))
})

test_that("livestock area_key = polity_area leaves no disagreeing key", {
  fix <- off_bucket_livestock()
  testthat::local_mocked_bindings(
    .cell_polity_bucket_lookup = function() {
      tibble::tibble(
        area_code = c(68L, 276L, 277L),
        polity_area_code = c(68L, 206L, 206L)
      )
    },
    .package = "whep"
  )

  result <- whep::build_gridded_livestock(
    fix$livestock_data,
    gridded_pasture,
    gridded_cropland,
    fix$country_grid,
    years = 2000L,
    area_key = "polity_area"
  )

  expect_equal(sum(result$area_code != result$polity_area_code), 0L)
  expect_equal(whep:::.cell_polity_off_bucket(result), integer(0))
  labels <- dplyr::distinct(
    result,
    area_code,
    reporting_polity_code,
    reporting_polity_name
  )
  expect_equal(nrow(labels), dplyr::n_distinct(result$area_code))
})

test_that("livestock area_key = polity_area carries the raw code and mass", {
  fix <- off_bucket_livestock()
  testthat::local_mocked_bindings(
    .cell_polity_bucket_lookup = function() {
      tibble::tibble(
        area_code = c(68L, 276L, 277L),
        polity_area_code = c(68L, 206L, 206L)
      )
    },
    .package = "whep"
  )

  keyed <- whep::build_gridded_livestock(
    fix$livestock_data,
    gridded_pasture,
    gridded_cropland,
    fix$country_grid,
    years = 2000L,
    area_key = "polity_area"
  )
  raw <- suppressWarnings(whep::build_gridded_livestock(
    fix$livestock_data,
    gridded_pasture,
    gridded_cropland,
    fix$country_grid,
    years = 2000L
  ))

  expect_equal(sum(keyed$heads), sum(raw$heads), tolerance = 1e-9)
  expect_equal(sum(keyed$manure_n_mg), sum(raw$manure_n_mg), tolerance = 1e-9)
  shared <- dplyr::filter(keyed, lon == 0.75)
  expect_equal(nrow(shared), 1L)
  expect_equal(shared$grid_area_code, "276+277")
  expect_equal(
    shared$heads,
    sum(dplyr::filter(raw, lon == 0.75)$heads),
    tolerance = 1e-9
  )
  expect_equal(dplyr::filter(keyed, area_code == 68L)$grid_area_code, "68")
})

test_that("build_gridded_livestock rejects an unknown area_key", {
  fix <- off_bucket_livestock()

  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      gridded_pasture,
      gridded_cropland,
      fix$country_grid,
      years = 2000L,
      area_key = "polity"
    ),
    class = "rlang_error"
  )
})

# -- Reporting areas the grid cannot represent at all (whep#461) ---------
#
# `.warn_unallocated_livestock()` fires per species per year, so a country the
# grid has no cell for at all is one more entry in a list that is already
# long. Substituting a crosswalk keyed on a different reporting-code vintage
# deletes such a country outright; report that once, on its own, with the
# heads at stake.
test_that("a re-keyed grid names the countries it deletes, with heads", {
  # `cell_area_frac` is explicit because C8/S-A5 forbids the share-less grid
  # this fixture arrived with: `.abort_missing_polity_share()` refuses a
  # crosswalk carrying no share rather than defaulting it to 1. `1` is the
  # honest value here -- each cell is owned outright by the polity keyed on it
  # -- so the deleted-country behaviour under test is unchanged.
  retired_grid <- tibble::tribble(
    ~lon,  ~lat, ~area_code, ~cell_area_frac,
    0.25, 50.25,         1L,               1,
    0.75, 50.25,         1L,               1,
    1.25, 50.25,        62L,               1
  )

  warnings <- testthat::capture_warnings(
    result <- whep::build_gridded_livestock(
      livestock_data,
      gridded_pasture,
      gridded_cropland,
      retired_grid,
      years = 2000L
    )
  )

  expect_match(warnings, "no cell in .*country_grid.* at all", all = FALSE)
  expect_match(warnings, "11000 head", all = FALSE)
  expect_false(2L %in% result$area_code)
})

test_that("a grid holding every country raises no missing-reporter warning", {
  fn <- whep:::.warn_grid_missing_reporters

  expect_no_warning(fn(livestock_data, country_grid, "heads", "head"))
})

# -- proxy_method (whep#1000, T15a-i) -----------------------------------
#
# `glw_density` used to be tried first and silently abandoned per species
# per year whenever it produced no cell, so one output could mix GLW3 and
# LUH2 evidence with nothing recording which group ran on what. The proxy
# is now selected, refused when its inputs are missing, and stamped on
# every row.

test_that("the default proxy_method reproduces the LUH2 allocation", {
  # Captured from the engine as it stood before `proxy_method` existed
  # (commit 44721cd4, printed at 17 significant digits). The claim under
  # test is that the default path is the same arithmetic, not merely a
  # conserving one: every one of these nine values is a share of a national
  # total that ships in `gridded_livestock.parquet`.
  expected <- tibble::tibble(
    year = c(rep(2000L, 6L), rep(2001L, 3L)),
    species_group = c(
      "cattle",
      "cattle",
      "cattle",
      "pigs",
      "pigs",
      "sheep_goats",
      "cattle",
      "cattle",
      "cattle"
    ),
    area_code = c(1L, 1L, 2L, 1L, 1L, 2L, 1L, 1L, 2L),
    lon = c(0.25, 0.75, 1.25, 0.25, 0.75, 1.25, 0.25, 0.75, 1.25),
    lat = 50.25,
    heads = c(
      6153.8461538461543,
      3846.1538461538462,
      8000,
      3076.9230769230771,
      1923.0769230769231,
      3000,
      6461.5384615384619,
      4038.4615384615386,
      8200
    ),
    enteric_ch4_kt = c(
      0.61538461538461542,
      0.38461538461538464,
      0.80000000000000004,
      0,
      0,
      0.10000000000000001,
      0.67692307692307696,
      0.42307692307692313,
      0.81999999999999995
    ),
    manure_n_mg = c(
      30.769230769230770,
      19.230769230769234,
      40,
      12.307692307692308,
      7.6923076923076925,
      5,
      32.307692307692307,
      20.192307692307693,
      41
    )
  )

  result <- build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid
  )

  expect_equal(
    dplyr::select(result, dplyr::all_of(names(expected))),
    expected,
    tolerance = 1e-12
  )
  # The only schema change is one appended column: a consumer selecting by
  # position or binding to an older parquet keeps working.
  expect_identical(
    names(result),
    c(
      "year",
      "area_code",
      "polity_area_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "species_group",
      "lon",
      "lat",
      "heads",
      "enteric_ch4_kt",
      "manure_n_mg",
      "method_livestock_proxy"
    )
  )
  expect_setequal(result$method_livestock_proxy, "luh2_area")
})

test_that("grass weighting is recorded per group, not per call", {
  # `.build_proxy_grid()` multiplies by grass NPP for the pasture and
  # rangeland proxies only, so pigs on the cropland proxy stay on area
  # weights in the very same call and must say so.
  grass_npp <- tibble::tribble(
    ~lon, ~lat, ~grass_npp,
    0.25, 50.25, 300,
    0.75, 50.25, 500,
    1.25, 50.25, 200
  )

  result <- build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid,
    grass_productivity = grass_npp
  )

  methods <- result |>
    dplyr::distinct(species_group, method_livestock_proxy) |>
    dplyr::arrange(species_group)
  expect_identical(
    methods$species_group,
    c("cattle", "pigs", "sheep_goats")
  )
  expect_identical(
    methods$method_livestock_proxy,
    c("luh2_grass", "luh2_area", "luh2_grass")
  )
})

test_that("method_livestock_proxy survives the polity_area re-key", {
  # The column is a key, not a value, so it must not stop two reporting
  # areas of one bucket folding into a single cell row.
  fix <- off_bucket_livestock()
  testthat::local_mocked_bindings(
    .cell_polity_bucket_lookup = function() {
      tibble::tibble(
        area_code = c(68L, 276L, 277L),
        polity_area_code = c(68L, 206L, 206L)
      )
    },
    .package = "whep"
  )

  keyed <- whep::build_gridded_livestock(
    fix$livestock_data,
    gridded_pasture,
    gridded_cropland,
    fix$country_grid,
    years = 2000L,
    area_key = "polity_area"
  )

  expect_setequal(keyed$method_livestock_proxy, "luh2_area")
  expect_equal(nrow(keyed), 3L)
  expect_equal(sum(keyed$heads), 16000, tolerance = 1e-9)
})

# GLW3 density and the LUH2 extent disagree on purpose here: cell 1.25 holds
# almost all the density and no land use at all, so an implementation that
# forgets the extent mask puts 96% of the herd in a cell LUH2 says is empty,
# and one that quietly reverts to the LUH2 proxy reproduces the 800/1300
# pasture split instead of the 1/3 density split.
.glw_livestock_fixture <- function() {
  list(
    livestock_data = tibble::tribble(
      ~year, ~area_code, ~species_group, ~heads,
      2000L,         1L,       "cattle",  10000
    ),
    gridded_pasture = tibble::tribble(
      ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
      0.25, 50.25, 2000L,         600,           200,
      0.75, 50.25, 2000L,         400,           100,
      1.25, 50.25, 2000L,           0,             0
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      0.25, 50.25, 2000L,          800,
      0.75, 50.25, 2000L,          500,
      1.25, 50.25, 2000L,            0
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat, ~area_code, ~cell_area_frac,
      0.25, 50.25,         1L,               1,
      0.75, 50.25,         1L,               1,
      1.25, 50.25,         1L,               1
    ),
    glw_density = tibble::tribble(
      ~lon,  ~lat, ~species_group, ~density,
      0.25, 50.25,       "cattle",        1,
      0.75, 50.25,       "cattle",        3,
      1.25, 50.25,       "cattle",       96
    )
  )
}

test_that("proxy_method glw3 allocates by density, masked by LUH2 extent", {
  fix <- .glw_livestock_fixture()

  result <- whep::build_gridded_livestock(
    fix$livestock_data,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid,
    glw_density = fix$glw_density,
    proxy_method = "glw3"
  )

  by_lon <- stats::setNames(result$heads, result$lon)
  expect_setequal(names(by_lon), c("0.25", "0.75"))
  expect_equal(unname(by_lon[["0.25"]]), 2500, tolerance = 1e-9)
  expect_equal(unname(by_lon[["0.75"]]), 7500, tolerance = 1e-9)
  expect_equal(sum(result$heads), 10000, tolerance = 1e-9)
  expect_setequal(result$method_livestock_proxy, "glw3")

  # The discriminator against a silent revert to the LUH2 pasture proxy.
  expect_false(isTRUE(all.equal(
    unname(by_lon[["0.25"]]),
    10000 * 800 / 1300
  )))
})

test_that("proxy_method glw3 aborts when glw_density is NULL", {
  fix <- .glw_livestock_fixture()

  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid,
      proxy_method = "glw3"
    ),
    "glw_density"
  )
})

test_that("proxy_method glw3 aborts for a group the density table misses", {
  fix <- .glw_livestock_fixture()
  fix$livestock_data <- dplyr::bind_rows(
    fix$livestock_data,
    tibble::tibble(
      year = 2000L,
      area_code = 1L,
      species_group = "pigs",
      heads = 500
    )
  )

  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid,
      glw_density = fix$glw_density,
      proxy_method = "glw3"
    ),
    "pigs"
  )
})

test_that("proxy_method glw3 aborts on a group with no positive density", {
  # Present in the table but zero everywhere: the same silent revert as an
  # absent group, so it is refused the same way.
  fix <- .glw_livestock_fixture()
  fix$glw_density$density <- c(0, 0, NA)

  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid,
      glw_density = fix$glw_density,
      proxy_method = "glw3"
    ),
    "cattle"
  )
})

test_that("glw_density under the luh2 method is warned about, not used", {
  fix <- .glw_livestock_fixture()

  expect_warning(
    result <- whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid,
      glw_density = fix$glw_density
    ),
    "ignored"
  )

  by_lon <- stats::setNames(result$heads, result$lon)
  expect_equal(
    unname(by_lon[["0.25"]]),
    10000 * 800 / 1300,
    tolerance = 1e-9
  )
  expect_setequal(result$method_livestock_proxy, "luh2_area")
})

test_that("build_gridded_livestock rejects an unknown proxy_method", {
  expect_error(
    build_gridded_livestock(
      livestock_data,
      gridded_pasture,
      gridded_cropland,
      country_grid,
      proxy_method = "glw4"
    ),
    class = "rlang_error"
  )
})

test_that("a group whose proxy has no weighted cell is reported", {
  # Camels take the rangeland proxy; with no rangeland the group's national
  # total is dropped for the year before `.warn_unallocated_livestock()`
  # can see it, so the drop is reported here or nowhere.
  ld <- tibble::tribble(
    ~year, ~area_code, ~species_group, ~heads,
    2000L,         1L,       "camels",    500,
    2000L,         1L,       "cattle",   1000
  )
  pasture <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    0.25, 50.25, 2000L,         600,             0
  )
  cropland <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    0.25, 50.25, 2000L,          800
  )
  cg <- tibble::tribble(
    ~lon,  ~lat, ~area_code, ~cell_area_frac,
    0.25, 50.25,         1L,               1
  )

  expect_warning(
    result <- build_gridded_livestock(ld, pasture, cropland, cg),
    "camels"
  )
  expect_setequal(result$species_group, "cattle")
  expect_equal(sum(result$heads), 1000, tolerance = 1e-9)
})

test_that(".livestock_proxy_types keeps the first proxy of a repeated group", {
  # `.read_livestock_mapping()` hands "other" over twice: cropland from
  # items 1140/1150 and mixed from 1171 in
  # inst/extdata/livestock_mapping.csv. Taking the first is what the
  # replaced `proxy_row$spatial_proxy[1]` lookup did.
  species_proxy <- tibble::tribble(
    ~species_group, ~spatial_proxy,
    "other",        "cropland",
    "other",        "mixed"
  )
  expect_identical(
    whep:::.livestock_proxy_types(species_proxy, "other"),
    c(other = "cropland")
  )
})

test_that(".livestock_proxy_types refuses an unknown proxy class", {
  # `.build_glw_proxy_grid()`'s switch has no default, so an unchecked class
  # returns NULL land use and fails somewhere unrelated.
  species_proxy <- tibble::tribble(
    ~species_group, ~spatial_proxy,
    "cattle",       "savanna"
  )
  expect_error(
    whep:::.livestock_proxy_types(species_proxy, "cattle"),
    "savanna"
  )
})

test_that(".livestock_proxy_types treats an NA proxy as unmapped", {
  species_proxy <- tibble::tibble(
    species_group = "cattle",
    spatial_proxy = NA_character_
  )
  expect_error(
    whep:::.livestock_proxy_types(species_proxy, "cattle"),
    "cattle"
  )
})

test_that(".livestock_proxy_method labels the regime, not the cell", {
  fn <- whep:::.livestock_proxy_method
  grass <- tibble::tibble(lon = 0.25, lat = 50.25, grass_npp = 1)

  expect_identical(fn("glw3", "pasture", NULL), "glw3")
  expect_identical(fn("glw3", "cropland", grass), "glw3")
  expect_identical(fn("luh2", "pasture", NULL), "luh2_area")
  expect_identical(fn("luh2", "pasture", grass), "luh2_grass")
  expect_identical(fn("luh2", "rangeland", grass), "luh2_grass")
  # Grass NPP never reaches the cropland or mixed weights.
  expect_identical(fn("luh2", "cropland", grass), "luh2_area")
  expect_identical(fn("luh2", "mixed", grass), "luh2_area")
})

# -- Unmatched legacy area codes warn and drop cleanly (#1674) -------------

test_that("a code with no grid cell is warned and dropped without folding", {
  national <- tibble::tribble(
    ~year, ~area_code, ~species_group, ~heads, ~manure_n_mg,
    2000L,       276L,       "cattle",   6000,          30,
    2000L,       277L,       "cattle",   2000,          10,
    2000L,        68L,       "cattle",   4000,          20
  )
  grid <- tibble::tribble(
    ~lon,  ~lat, ~area_code, ~cell_area_frac,
    1.25, 50.25,        68L,               1
  )

  warnings <- testthat::capture_warnings(
    result <- whep::build_gridded_livestock(
      national,
      gridded_pasture,
      gridded_cropland,
      grid,
      years = 2000L
    )
  )
  expect_match(warnings, "8000 head", all = FALSE)
  expect_setequal(result$area_code, 68L)
})

test_that("Sudan (former)'s final-year herd finds its cells year-aware", {
  # FAOSTAT books 2011 to Sudan (former), 206, while the year-aware support's
  # `SUD-1956-2011` holds cells through 2010 only; from 2011 the grid carries
  # 276 and 277. Without the unfolded support the 2011 herd matched nothing
  # -- 175.9 M head on the registered pin. With it, the reconciler hands the
  # successors' cells back to 206 for that one year (whep#1312).
  national <- tibble::tribble(
    ~year, ~area_code, ~species_group, ~heads, ~manure_n_mg,
    2011L,       206L,       "cattle",   9000,          45
  )
  grid <- tibble::tribble(
    ~lon,  ~lat, ~area_code, ~cell_area_frac, ~start_year, ~end_year,
    0.25, 50.25,       206L,               1,       1956L,     2011L,
    0.75, 50.25,       206L,               1,       1956L,     2011L,
    0.25, 50.25,       276L,               1,       2011L,     2025L,
    0.75, 50.25,       277L,               1,       2011L,     2025L
  )
  support <- tibble::tribble(
    ~polity_code,     ~start_year, ~end_year,
    "SUD-1956-2011",        1956L,     2011L,
    "SDN-2011-2025",        2011L,     2025L,
    "SSD-2011-2025",        2011L,     2025L
  )
  pasture <- dplyr::mutate(
    dplyr::filter(gridded_pasture, year == 2000L),
    year = 2011L
  )
  cropland <- dplyr::mutate(
    dplyr::filter(gridded_cropland, year == 2000L),
    year = 2011L
  )

  dropped <- suppressMessages(testthat::capture_warnings(
    whep::build_gridded_livestock(national, pasture, cropland, grid)
  ))
  expect_match(dropped, "9000", all = FALSE)

  result <- suppressWarnings(suppressMessages(whep::build_gridded_livestock(
    national,
    pasture,
    cropland,
    grid,
    polity_support = support
  )))
  expect_equal(sum(result$heads), 9000)
  expect_equal(sum(result$manure_n_mg), 45)
  expect_setequal(result$area_code, 206L)
})

# -- Polity-native (polity_code, year) livestock spatialization --------------

test_that("build_gridded_livestock allocates natively on polity_code with mass conservation", {
  polity_livestock <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~heads, ~enteric_ch4_kt,
    1989L, "AAA-1900-1990", "cattle",         5000,            12.5,
    1989L, "BBB-1900-1990", "cattle",         3000,             7.5,
    1989L, "AAA-1900-1990", "pigs",           2000,             1.2,
    1990L, "CCC-1990-2025", "cattle",         9000,            22.5
  )
  polity_grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_frac,
    0.25, 50.25, "AAA-1900-1990",       1900L,     1990L,             0.4,
    0.25, 50.25, "BBB-1900-1990",       1900L,     1990L,             0.6,
    0.75, 50.25, "AAA-1900-1990",       1900L,     1990L,             1.0,
    0.25, 50.25, "CCC-1990-2025",       1990L,     2025L,             1.0,
    0.75, 50.25, "CCC-1990-2025",       1990L,     2025L,             1.0
  )
  pasture <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    0.25, 50.25, 1989L,         500,           100,
    0.75, 50.25, 1989L,         300,           100,
    0.25, 50.25, 1990L,         600,           200,
    0.75, 50.25, 1990L,         200,           200
  )
  cropland <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    0.25, 50.25, 1989L,          400,
    0.75, 50.25, 1989L,          600,
    0.25, 50.25, 1990L,          500,
    0.75, 50.25, 1990L,          500
  )

  result <- suppressMessages(whep::build_gridded_livestock(
    polity_livestock,
    pasture,
    cropland,
    polity_grid
  ))

  expect_false("area_code" %in% names(result))
  expect_false("polity_area_code" %in% names(result))
  expect_true("polity_code" %in% names(result))
  # Mass conservation invariant per (polity_code, year, species_group)
  totals <- result |>
    dplyr::summarise(
      gridded_heads = sum(.data$heads),
      gridded_ch4 = sum(.data$enteric_ch4_kt),
      .by = c("year", "polity_code", "species_group")
    ) |>
    dplyr::inner_join(
      polity_livestock,
      by = c("year", "polity_code", "species_group")
    )
  expect_equal(nrow(totals), nrow(polity_livestock))
  expect_equal(totals$gridded_heads, totals$heads)
  expect_equal(totals$gridded_ch4, totals$enteric_ch4_kt)
  expect_equal(sum(result$heads), sum(polity_livestock$heads))

  # Shared area_code metadata never merges distinct polities
  with_meta <- dplyr::mutate(polity_livestock, area_code = 999L)
  grid_meta <- dplyr::mutate(polity_grid, area_code = 999L)
  result_meta <- suppressMessages(whep::build_gridded_livestock(
    with_meta,
    pasture,
    cropland,
    grid_meta
  ))
  expect_equal(result_meta, result)

  # Failure branches: mixed keys, unsupported bucket fold, missing polity support
  expect_error(
    whep::build_gridded_livestock(
      polity_livestock,
      pasture,
      cropland,
      dplyr::select(grid_meta, -"polity_code")
    ),
    class = "whep_polity_key"
  )
  expect_error(
    whep::build_gridded_livestock(
      polity_livestock,
      pasture,
      cropland,
      polity_grid,
      area_key = "polity_area"
    ),
    class = "whep_polity_key"
  )
  missing_target <- dplyr::bind_rows(
    polity_livestock,
    tibble::tibble(
      year = 1989L,
      polity_code = "ZZZ-1900-1990",
      species_group = "cattle",
      heads = 100,
      enteric_ch4_kt = 0.2
    )
  )
  expect_error(
    whep::build_gridded_livestock(
      missing_target,
      pasture,
      cropland,
      polity_grid
    ),
    class = "whep_polity_support"
  )
})

test_that("pure polity_code livestock matches legacy area_code across proxy modes", {
  code_map <- c("1" = "ARM-1991-2025", "2" = "AFG-1919-2025")
  polity_ls <- livestock_data |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
  polity_grid <- country_grid |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
  grass_npp <- tibble::tribble(
    ~lon,  ~lat,  ~grass_npp,
    0.25, 50.25,         300,
    0.75, 50.25,         500,
    1.25, 50.25,         200
  )
  manure_pat <- tibble::tribble(
    ~lon,  ~lat, ~manure_intensity,
    0.25, 50.25,               1.0,
    0.75, 50.25,               0.2,
    1.25, 50.25,               0.6
  )

  legacy <- suppressMessages(whep::build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid,
    manure_pattern = manure_pat,
    grass_productivity = grass_npp
  ))
  native <- suppressMessages(whep::build_gridded_livestock(
    polity_ls,
    gridded_pasture,
    gridded_cropland,
    polity_grid,
    manure_pattern = manure_pat,
    grass_productivity = grass_npp
  ))

  expect_false("area_code" %in% names(native))
  expect_equal(
    dplyr::arrange(native, year, species_group, lon, lat)[
      c(
        "year",
        "species_group",
        "lon",
        "lat",
        "heads",
        "enteric_ch4_kt",
        "manure_n_mg",
        "method_livestock_proxy"
      )
    ],
    dplyr::arrange(legacy, year, species_group, lon, lat)[
      c(
        "year",
        "species_group",
        "lon",
        "lat",
        "heads",
        "enteric_ch4_kt",
        "manure_n_mg",
        "method_livestock_proxy"
      )
    ],
    tolerance = 1e-12
  )

  # reporting_polity_code without area_code promotes cleanly via .ensure_polity_key()
  promoted <- suppressMessages(whep::build_gridded_livestock(
    dplyr::rename(polity_ls, reporting_polity_code = "polity_code"),
    gridded_pasture,
    gridded_cropland,
    dplyr::rename(polity_grid, reporting_polity_code = "polity_code"),
    manure_pattern = manure_pat,
    grass_productivity = grass_npp
  ))
  expect_identical(promoted, native)
})

test_that("area_code-only livestock keys at boundary onto polity_code-only grid (whep#1812)", {
  # Pre-rebuild pin schema: area_code + year, no polity_code, paired with a
  # polity_code-only carbon grid.
  polity_grid <- country_grid |>
    dplyr::mutate(
      polity_code = dplyr::if_else(
        .data$area_code == 1L,
        "ARM-1991-2025",
        "AFG-1919-2025"
      )
    ) |>
    dplyr::select(-"area_code")
  polity_ls <- livestock_data |>
    dplyr::mutate(
      polity_code = dplyr::if_else(
        .data$area_code == 1L,
        "ARM-1991-2025",
        "AFG-1919-2025"
      )
    ) |>
    dplyr::select(-"area_code")

  from_pin <- suppressMessages(whep::build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    polity_grid
  ))
  from_native <- suppressMessages(whep::build_gridded_livestock(
    polity_ls,
    gridded_pasture,
    gridded_cropland,
    polity_grid
  ))

  expect_false("area_code" %in% names(from_pin))
  expect_true("polity_code" %in% names(from_pin))
  expect_equal(
    dplyr::arrange(from_pin, year, polity_code, species_group, lon, lat),
    dplyr::arrange(from_native, year, polity_code, species_group, lon, lat),
    tolerance = 1e-12
  )
  expect_equal(sum(from_pin$heads), sum(livestock_data$heads))
})

test_that("native livestock reconciles lineage, terminal-year and pre-1961 polities (whep#1812)", {
  # 1. Routed reporting polities (CYP-RA, ISR-RA, MAR-XESH) resolve onto their
  #    support polities (CYP-1879-2025, ISR-1979-2025, MAR-1979-2025) in 2015.
  ls_2015 <- tibble::tribble(
    ~year, ~polity_code,         ~species_group, ~heads,
    2015L, "CYP-RA-1975-2025",   "cattle",        1000,
    2015L, "ISR-RA-1967-2025",   "cattle",        2000,
    2015L, "MAR-XESH-1975-2025", "cattle",        3000
  )
  grid_2015 <- tibble::tribble(
    ~lon,   ~lat,  ~polity_code,    ~year, ~cell_area_frac,
    33.25, 35.25, "CYP-1879-2025",  2015L, 1,
    34.75, 31.75, "ISR-1979-2025",  2015L, 1,
    -6.75, 33.75, "MAR-1979-2025",  2015L, 1
  )
  past_2015 <- tibble::tribble(
    ~lon,   ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    33.25, 35.25, 2015L,  500,         100,
    34.75, 31.75, 2015L,  500,         100,
    -6.75, 33.75, 2015L,  500,         100
  )
  crop_2015 <- dplyr::transmute(past_2015, lon, lat, year, cropland_ha = 500)

  out_2015 <- suppressMessages(whep::build_gridded_livestock(
    ls_2015,
    past_2015,
    crop_2015,
    grid_2015
  ))
  expect_equal(sum(out_2015$heads), 6000, tolerance = 1e-10)

  # 2. Terminal dissolution year: SUD-1956-2011 in 2011 reclaims SDN + SSD cells.
  ls_2011 <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~heads,
    2011L, "SUD-1956-2011", "cattle",        8000
  )
  grid_2011 <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~cell_area_frac,
    30.25, 15.25, "SDN-2011-2025", 2011L, 1,
    30.25,  7.25, "SSD-2011-2025", 2011L, 1
  )
  past_2011 <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    30.25, 15.25, 2011L,  600,        0,
    30.25,  7.25, 2011L,  200,        0
  )
  crop_2011 <- dplyr::transmute(past_2011, lon, lat, year, cropland_ha = 400)

  out_2011 <- suppressMessages(whep::build_gridded_livestock(
    ls_2011,
    past_2011,
    crop_2011,
    grid_2011
  ))
  expect_true(all(out_2011$polity_code == "SUD-1956-2011"))
  expect_equal(sum(out_2011$heads), 8000, tolerance = 1e-10)
  expect_equal(
    out_2011$heads[out_2011$lat == 15.25],
    6000,
    tolerance = 1e-10
  )

  # 3. Pre-1961 modern code (USA-1959-2025 in 1931) resolves onto USA-1912-1959.
  ls_1931 <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~heads,
    1931L, "USA-1959-2025", "cattle",        4000
  )
  grid_1931 <- tibble::tribble(
    ~lon,   ~lat,  ~polity_code,    ~year, ~cell_area_frac,
    -95.25, 40.25, "USA-1912-1959", 1931L, 1
  )
  past_1931 <- tibble::tribble(
    ~lon,   ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    -95.25, 40.25, 1931L, 1000,        500
  )
  crop_1931 <- dplyr::transmute(past_1931, lon, lat, year, cropland_ha = 500)

  out_1931 <- suppressMessages(whep::build_gridded_livestock(
    ls_1931,
    past_1931,
    crop_1931,
    grid_1931
  ))
  expect_equal(sum(out_1931$heads), 4000, tolerance = 1e-10)

  # 4. Policy-12 containment fallback: BDI/RWA -> RWB-1922-1962 in 1961.
  ls_1961 <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~heads,
    1961L, "BDI-1922-1962", "cattle",        1200,
    1961L, "RWA-1922-1962", "cattle",         800
  )
  grid_1961 <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~cell_area_frac,
    29.75, -2.25, "RWB-1922-1962", 1961L, 1
  )
  past_1961 <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    29.75, -2.25, 1961L, 500,         100
  )
  crop_1961 <- dplyr::transmute(past_1961, lon, lat, year, cropland_ha = 300)
  out_1961 <- suppressMessages(whep::build_gridded_livestock(
    ls_1961,
    past_1961,
    crop_1961,
    grid_1961
  ))
  expect_identical(out_1961$polity_code, "RWB-1922-1962")
  expect_equal(sum(out_1961$heads), 2000, tolerance = 1e-10)

  # 5. Boundary-keyed legacy pin warns (classed) and drops genuinely uncelled
  #    polities while conserving heads of all matched polities.
  ls_subset <- dplyr::bind_rows(
    livestock_data,
    tibble::tibble(
      year = 2000L,
      area_code = 203L,
      species_group = "cattle",
      heads = 500,
      enteric_ch4_kt = 1,
      manure_n_mg = 10
    )
  )
  polity_grid <- country_grid |>
    dplyr::mutate(
      polity_code = dplyr::if_else(
        .data$area_code == 1L,
        "ARM-1991-2025",
        "AFG-1919-2025"
      )
    ) |>
    dplyr::select(-"area_code")
  expect_warning(
    out_sub <- suppressMessages(whep::build_gridded_livestock(
      ls_subset,
      gridded_pasture,
      gridded_cropland,
      polity_grid
    )),
    class = "whep_livestock_unmatched_polity"
  )
  expect_equal(sum(out_sub$heads), sum(livestock_data$heads), tolerance = 1e-10)
})

test_that("dual-key livestock pin runs cleanly on legacy area_code-only grid", {
  dual_ls <- livestock_data |>
    dplyr::mutate(
      polity_code = dplyr::if_else(
        .data$area_code == 1L,
        "ARM-1991-2025",
        "AFG-1919-2025"
      )
    )
  expected <- suppressMessages(whep::build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid
  ))
  got <- suppressMessages(whep::build_gridded_livestock(
    dual_ls,
    gridded_pasture,
    gridded_cropland,
    country_grid
  ))
  expect_equal(got, expected, tolerance = 1e-12)
  expect_true("area_code" %in% names(got))

  # Pure polity_code livestock (no area_code) on area_code-only grid still aborts.
  expect_error(
    whep::build_gridded_livestock(
      dplyr::select(dual_ls, -"area_code"),
      gridded_pasture,
      gridded_cropland,
      country_grid
    ),
    class = "whep_polity_key"
  )
})

# -- Extended offline proxies, GLW3 variants, provenance, and edge cases ------

.sl_nat_fixture <- function() {
  list(
    livestock_data = tibble::tribble(
      ~year, ~polity_code,    ~species_group, ~heads, ~enteric_ch4_kt, ~manure_n_mg,
      2000L, "AAA-1900-2025", "cattle",        10000,            10.0,        500.0,
      2000L, "AAA-1900-2025", "camels",         4000,             2.0,        120.0,
      2000L, "AAA-1900-2025", "pigs",           6000,             0.6,        180.0,
      2000L, "AAA-1900-2025", "other",          2000,             0.2,         40.0
    ),
    gridded_pasture = tibble::tribble(
      ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
      0.25, 50.25, 2000L,         700,           100,
      0.75, 50.25, 2000L,         100,           300
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      0.25, 50.25, 2000L,          200,
      0.75, 50.25, 2000L,          800
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat,  ~polity_code,    ~cell_area_frac, ~polycell_id, ~cell_id,
      0.25, 50.25, "AAA-1900-2025",              1.0, "pc-1",       "c-1",
      0.75, 50.25, "AAA-1900-2025",              1.0, "pc-2",       "c-2"
    )
  )
}

test_that("rangeland, mixed (aligned and misaligned), and zero-manure proxies conserve mass", {
  fix <- .sl_nat_fixture()

  out <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid
  ))

  # Cell identifiers preserved on native output
  expect_true(all(c("polycell_id", "cell_id") %in% names(out)))
  expect_setequal(out$cell_id, c("c-1", "c-2"))

  # Per-(year, polity_code, species_group) conservation across all value cols
  agg <- out |>
    dplyr::summarise(
      heads_out = sum(.data$heads),
      ch4_out = sum(.data$enteric_ch4_kt),
      n_out = sum(.data$manure_n_mg),
      .by = c("year", "polity_code", "species_group")
    ) |>
    dplyr::inner_join(
      fix$livestock_data,
      by = c("year", "polity_code", "species_group")
    )
  expect_equal(nrow(agg), nrow(fix$livestock_data))
  expect_equal(agg$heads_out, agg$heads, tolerance = 1e-12)
  expect_equal(agg$ch4_out, agg$enteric_ch4_kt, tolerance = 1e-12)
  expect_equal(agg$n_out, agg$manure_n_mg, tolerance = 1e-12)

  # Camels use rangeland_ha ONLY: 100 vs 300 -> 25% / 75%
  cam <- out |>
    dplyr::filter(.data$species_group == "camels") |>
    dplyr::arrange(.data$lon)
  expect_equal(cam$heads, c(1000, 3000), tolerance = 1e-12)

  # Other uses 0.5*(pasture+rangeland) + 0.5*cropland:
  # cell 0.25: 0.5*800 + 0.5*200 = 500; cell 0.75: 0.5*400 + 0.5*800 = 600
  oth <- out |>
    dplyr::filter(.data$species_group == "other") |>
    dplyr::arrange(.data$lon)
  expect_equal(oth$heads, 2000 * c(500, 600) / 1100, tolerance = 1e-12)

  # Misaligned pasture and cropland cell sets exercise outer-merge mixed branch
  past_mis <- fix$gridded_pasture[1L, ]
  crop_mis <- fix$gridded_cropland[2L, ]
  out_mis <- suppressMessages(whep::build_gridded_livestock(
    dplyr::filter(fix$livestock_data, .data$species_group == "other"),
    past_mis,
    crop_mis,
    fix$country_grid
  )) |>
    dplyr::arrange(.data$lon)
  # cell 0.25 has 0.5*800 = 400; cell 0.75 has 0.5*800 = 400 -> 50/50 split
  expect_equal(out_mis$heads, c(1000, 1000), tolerance = 1e-12)

  # Grass NPP scales rangeland (camels -> luh2_grass) but leaves mixed untouched
  grass_a <- tibble::tribble(
    ~lon,  ~lat, ~grass_npp,
    0.25, 50.25,        6.0,
    0.75, 50.25,        1.0
  )
  out_g <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid,
    grass_productivity = grass_a
  ))
  cam_g <- out_g |>
    dplyr::filter(.data$species_group == "camels") |>
    dplyr::arrange(.data$lon)
  oth_g <- out_g |>
    dplyr::filter(.data$species_group == "other") |>
    dplyr::arrange(.data$lon)
  # Camels weights: 100*6 = 600 vs 300*1 = 300 -> 2/3 and 1/3
  expect_equal(cam_g$heads, 4000 * c(2, 1) / 3, tolerance = 1e-12)
  expect_setequal(cam_g$method_livestock_proxy, "luh2_grass")
  expect_equal(oth_g$heads, oth$heads, tolerance = 1e-12)
  expect_setequal(oth_g$method_livestock_proxy, "luh2_area")

  # All-zero manure_pattern joins cleanly (max_intensity == 0 guard, no NaN)
  mp_zero <- tibble::tribble(
    ~lon,  ~lat, ~manure_intensity,
    0.25, 50.25,                 0,
    0.75, 50.25,                 0
  )
  out_z <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid,
    manure_pattern = mp_zero
  ))
  expect_equal(out_z$heads, out$heads, tolerance = 1e-12)
  expect_false(any(is.nan(out_z$heads)))

  # Combined manure_pattern + grass_productivity conserves every column
  mp_pos <- tibble::tribble(
    ~lon,  ~lat, ~manure_intensity,
    0.25, 50.25,               0.2,
    0.75, 50.25,               1.0
  )
  out_both <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid,
    manure_pattern = mp_pos,
    grass_productivity = grass_a
  ))
  expect_equal(
    sum(out_both$heads),
    sum(fix$livestock_data$heads),
    tolerance = 1e-12
  )
  expect_equal(
    sum(out_both$manure_n_mg),
    sum(fix$livestock_data$manure_n_mg),
    tolerance = 1e-12
  )
})

test_that("GLW3 validates glw_variant, stamps glw3_da/glw3_aw, and masks all proxy types", {
  fix <- .sl_nat_fixture()
  # Add a 3rd cell with zero land use everywhere but huge GLW3 density
  past_3 <- dplyr::bind_rows(
    fix$gridded_pasture,
    tibble::tibble(
      lon = 1.25,
      lat = 50.25,
      year = 2000L,
      pasture_ha = 0,
      rangeland_ha = 0
    )
  )
  crop_3 <- dplyr::bind_rows(
    fix$gridded_cropland,
    tibble::tibble(lon = 1.25, lat = 50.25, year = 2000L, cropland_ha = 0)
  )
  cg_3 <- dplyr::bind_rows(
    fix$country_grid,
    tibble::tibble(
      lon = 1.25,
      lat = 50.25,
      polity_code = "AAA-1900-2025",
      cell_area_frac = 1.0,
      polycell_id = "pc-3",
      cell_id = "c-3"
    )
  )
  glw_base <- tidyr::crossing(
    species_group = c("cattle", "camels", "pigs", "other"),
    tibble::tribble(
      ~lon,  ~lat, ~density,
      0.25, 50.25,        1,
      0.75, 50.25,        3,
      1.25, 50.25,      999
    )
  )

  # DA and AW variants stamp glw3_da / glw3_aw and respect LUH2 masks
  out_da <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data,
    past_3,
    crop_3,
    cg_3,
    glw_density = dplyr::mutate(glw_base, glw_variant = "DA"),
    proxy_method = "glw3"
  ))
  out_aw <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data,
    past_3,
    crop_3,
    cg_3,
    glw_density = dplyr::mutate(glw_base, glw_variant = "AW"),
    proxy_method = "glw3"
  ))
  expect_setequal(out_da$method_livestock_proxy, "glw3_da")
  expect_setequal(out_aw$method_livestock_proxy, "glw3_aw")
  expect_false(1.25 %in% out_da$lon)
  expect_equal(
    sum(out_da$heads),
    sum(fix$livestock_data$heads),
    tolerance = 1e-12
  )
  # Every species follows 1:3 GLW3 density split across the two masked cells
  for (grp in c("cattle", "camels", "pigs", "other")) {
    sub <- out_da |>
      dplyr::filter(.data$species_group == grp) |>
      dplyr::arrange(.data$lon)
    tot <- fix$livestock_data$heads[fix$livestock_data$species_group == grp]
    expect_equal(sub$heads, tot * c(0.25, 0.75), tolerance = 1e-12)
  }

  # Mixed, unknown, NA glw_variant and missing columns all abort
  glw_mix <- dplyr::mutate(
    glw_base,
    glw_variant = ifelse(.data$species_group == "cattle", "DA", "AW")
  )
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      past_3,
      crop_3,
      cg_3,
      glw_density = glw_mix,
      proxy_method = "glw3"
    ),
    "glw_variant"
  )
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      past_3,
      crop_3,
      cg_3,
      glw_density = dplyr::mutate(glw_base, glw_variant = "XX"),
      proxy_method = "glw3"
    ),
    "glw_variant"
  )
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      past_3,
      crop_3,
      cg_3,
      glw_density = dplyr::mutate(glw_base, glw_variant = NA_character_),
      proxy_method = "glw3"
    ),
    "glw_variant"
  )
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      past_3,
      crop_3,
      cg_3,
      glw_density = dplyr::select(glw_base, -"density"),
      proxy_method = "glw3"
    ),
    "density"
  )

  # Positive GLW3 density only on zero-landuse cell warns empty proxy grid
  glw_empty_mask <- tibble::tribble(
    ~lon,  ~lat, ~species_group, ~density, ~glw_variant,
    1.25, 50.25,       "cattle",      100,         "DA"
  )
  expect_warning(
    out_em <- suppressMessages(whep::build_gridded_livestock(
      dplyr::filter(fix$livestock_data, .data$species_group == "cattle"),
      past_3,
      crop_3,
      cg_3,
      glw_density = glw_empty_mask,
      proxy_method = "glw3"
    )),
    "cattle"
  )
  expect_equal(nrow(out_em), 0L)
})

test_that("build_gridded_livestock propagates restricted provenance from every input", {
  fix <- .sl_nat_fixture()
  sp <- tibble::tribble(
    ~species_group, ~spatial_proxy,
    "cattle",       "pasture",
    "camels",       "rangeland",
    "pigs",         "cropland",
    "other",        "mixed"
  )
  mp <- tibble::tribble(
    ~lon,  ~lat, ~manure_intensity,
    0.25, 50.25,               1.0,
    0.75, 50.25,               0.5
  )
  gp <- tibble::tribble(
    ~lon,  ~lat, ~grass_npp,
    0.25, 50.25,        300,
    0.75, 50.25,        200
  )

  # Public inputs remain unmarked and publishable
  out_pub <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid,
    species_proxy = sp,
    manure_pattern = mp,
    grass_productivity = gp
  ))
  expect_identical(whep::whep_data_access(out_pub), "unknown")
  expect_no_error(whep::whep_assert_publishable(out_pub))

  # Each native input marked restricted propagates independently
  mark_r <- whep:::.mark_restricted_derived
  base_args <- list(
    livestock_data = fix$livestock_data,
    gridded_pasture = fix$gridded_pasture,
    gridded_cropland = fix$gridded_cropland,
    country_grid = fix$country_grid,
    species_proxy = sp,
    manure_pattern = mp,
    grass_productivity = gp
  )
  for (arg_nm in names(base_args)) {
    args_r <- base_args
    args_r[[arg_nm]] <- mark_r(args_r[[arg_nm]])
    out_r <- suppressMessages(do.call(whep::build_gridded_livestock, args_r))
    expect_identical(whep::whep_data_access(out_r), "restricted")
    expect_error(
      whep::whep_assert_publishable(out_r),
      class = "whep_restricted_publish"
    )
  }

  # Column-marked data_access = "restricted" on livestock_data (native + legacy)
  ld_col <- dplyr::mutate(fix$livestock_data, data_access = "restricted")
  out_col_nat <- suppressMessages(whep::build_gridded_livestock(
    ld_col,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid
  ))
  expect_identical(whep::whep_data_access(out_col_nat), "restricted")

  ld_leg_r <- mark_r(livestock_data)
  out_leg_r <- suppressMessages(whep::build_gridded_livestock(
    ld_leg_r,
    gridded_pasture,
    gridded_cropland,
    country_grid
  ))
  expect_identical(whep::whep_data_access(out_leg_r), "restricted")

  # Restricted glw_density propagates under proxy_method = "glw3"
  glw_r <- mark_r(tibble::tribble(
    ~lon,  ~lat, ~species_group, ~density, ~glw_variant,
    0.25, 50.25,       "cattle",        2,         "DA",
    0.75, 50.25,       "cattle",        3,         "DA"
  ))
  out_glw_r <- suppressMessages(whep::build_gridded_livestock(
    dplyr::filter(fix$livestock_data, .data$species_group == "cattle"),
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid,
    glw_density = glw_r,
    proxy_method = "glw3"
  ))
  expect_identical(whep::whep_data_access(out_glw_r), "restricted")

  # Restricted lineage/containment remap (BDI+RWA -> RWB) keeps restricted mark
  ls_1961_r <- mark_r(tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~heads,
    1961L, "BDI-1922-1962", "cattle",         1200,
    1961L, "RWA-1922-1962", "cattle",          800
  ))
  cg_1961 <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~cell_area_frac,
    29.75, -2.25, "RWB-1922-1962", 1961L,               1
  )
  p_1961 <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    29.75, -2.25, 1961L,         500,           100
  )
  c_1961 <- dplyr::transmute(p_1961, lon, lat, year, cropland_ha = 300)
  out_remap_r <- suppressMessages(whep::build_gridded_livestock(
    ls_1961_r,
    p_1961,
    c_1961,
    cg_1961
  ))
  expect_identical(whep::whep_data_access(out_remap_r), "restricted")

  # Boundary-keyed legacy pin on polity_code-only grid keeps restricted mark
  cg_pol <- country_grid |>
    dplyr::mutate(
      polity_code = dplyr::if_else(
        .data$area_code == 1L,
        "ARM-1991-2025",
        "AFG-1919-2025"
      )
    ) |>
    dplyr::select(-"area_code")
  out_pin_r <- suppressMessages(whep::build_gridded_livestock(
    ld_leg_r,
    gridded_pasture,
    gridded_cropland,
    cg_pol
  ))
  expect_identical(whep::whep_data_access(out_pin_r), "restricted")
})

test_that("interval aliases, epoch bucketing, and terminal-year interval splitting work", {
  # 1. valid_from/valid_to and from_year/to_year match start_year/end_year
  ls_yr <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~heads,
    1989L, "AAA-1900-1990", "cattle",         5000,
    1990L, "CCC-1990-2025", "cattle",         6000
  )
  cg_sy <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_frac,
    0.25, 50.25, "AAA-1900-1990",       1900L,     1990L,             1.0,
    0.25, 50.25, "CCC-1990-2025",       1990L,     2025L,             1.0
  )
  cg_vf <- dplyr::rename(
    cg_sy,
    valid_from = "start_year",
    valid_to = "end_year"
  )
  cg_fy <- dplyr::rename(cg_sy, from_year = "start_year", to_year = "end_year")
  past_2 <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    0.25, 50.25, 1989L,         500,           100,
    0.25, 50.25, 1990L,         600,           100
  )
  crop_2 <- dplyr::transmute(past_2, lon, lat, year, cropland_ha = 300)

  out_sy <- suppressMessages(whep::build_gridded_livestock(
    ls_yr,
    past_2,
    crop_2,
    cg_sy
  ))
  out_vf <- suppressMessages(whep::build_gridded_livestock(
    ls_yr,
    past_2,
    crop_2,
    cg_vf
  ))
  out_fy <- suppressMessages(whep::build_gridded_livestock(
    ls_yr,
    past_2,
    crop_2,
    cg_fy
  ))
  expect_identical(out_vf, out_sy)
  expect_identical(out_fy, out_sy)

  # 2. Terminal-year handback splits interval [2010, 2025) into before/moved/after
  #    and collapses border cells shared by SDN + SSD into one SUD cell (0.6+0.4=1).
  ls_sud <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~heads,
    2010L, "SDN-2011-2025", "cattle",         5000,
    2011L, "SUD-1956-2011", "cattle",         8000,
    2012L, "SDN-2011-2025", "cattle",         6000,
    2012L, "SSD-2011-2025", "cattle",         2000
  )
  cg_sud_int <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_frac,
    30.25, 15.25, "SDN-2011-2025",       2010L,     2025L,             0.6,
    30.25, 15.25, "SSD-2011-2025",       2010L,     2025L,             0.4,
    30.25,  7.25, "SSD-2011-2025",       2010L,     2025L,             1.0
  )
  past_sud <- tidyr::crossing(
    year = c(2010L, 2011L, 2012L),
    tibble::tribble(
      ~lon,  ~lat, ~pasture_ha, ~rangeland_ha,
      30.25, 15.25,        600,             0,
      30.25,  7.25,        200,             0
    )
  )
  crop_sud <- dplyr::transmute(past_sud, lon, lat, year, cropland_ha = 300)

  out_int <- suppressMessages(whep::build_gridded_livestock(
    ls_sud,
    past_sud,
    crop_sud,
    cg_sud_int
  ))
  # In 2011, cell (30.25, 15.25) collapsed to share 1.0 (weight 600) vs
  # cell (30.25, 7.25) share 1.0 (weight 200) -> 6000 and 2000 head.
  y2011 <- out_int |>
    dplyr::filter(.data$year == 2011L) |>
    dplyr::arrange(.data$lat)
  expect_identical(y2011$polity_code, c("SUD-1956-2011", "SUD-1956-2011"))
  expect_equal(y2011$heads, c(2000, 6000), tolerance = 1e-12)
  expect_equal(sum(out_int$heads), sum(ls_sud$heads), tolerance = 1e-12)

  # 3. Multi-year snapshot grid (no time cols) crosses years for handback
  cg_snap <- dplyr::select(cg_sud_int, -"start_year", -"end_year")
  out_snap <- suppressMessages(whep::build_gridded_livestock(
    dplyr::filter(ls_sud, .data$year >= 2011L),
    dplyr::filter(past_sud, .data$year >= 2011L),
    dplyr::filter(crop_sud, .data$year >= 2011L),
    cg_snap
  ))
  expect_equal(
    sum(out_snap$heads[out_snap$year == 2011L]),
    8000,
    tolerance = 1e-12
  )
  expect_setequal(
    out_snap$polity_code[out_snap$year == 2012L],
    c("SDN-2011-2025", "SSD-2011-2025")
  )

  # 4. Year with no valid country_grid rows aborts cleanly
  ls_oom <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~heads,
    2030L, "CCC-1990-2025", "cattle",         1000
  )
  expect_error(
    whep::build_gridded_livestock(
      ls_oom,
      dplyr::mutate(past_2[1L, ], year = 2030L),
      dplyr::mutate(crop_2[1L, ], year = 2030L),
      cg_sy
    ),
    class = "whep_polity_support"
  )

  # Legacy grid with no rows valid for requested year aborts at year loop
  cg_leg_int <- tibble::tribble(
    ~lon,  ~lat, ~area_code, ~start_year, ~end_year, ~cell_area_frac,
    0.25, 50.25,         1L,       1900L,     1990L,             1.0
  )
  expect_error(
    suppressWarnings(whep::build_gridded_livestock(
      tibble::tibble(
        year = 2000L,
        area_code = 1L,
        species_group = "cattle",
        heads = 100
      ),
      gridded_pasture,
      gridded_cropland,
      cg_leg_int
    )),
    "valid for year 2000"
  )
})

test_that("polity key guards, input validation, NA/zero edge cases, and immutability hold", {
  fix <- .sl_nat_fixture()

  # Non-character, NA, and blank polity_code abort with whep_polity_key
  expect_error(
    whep::build_gridded_livestock(
      dplyr::mutate(fix$livestock_data, polity_code = 1L),
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid
    ),
    class = "whep_polity_key"
  )
  expect_error(
    whep::build_gridded_livestock(
      dplyr::mutate(fix$livestock_data, polity_code = NA_character_),
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid
    ),
    class = "whep_polity_key"
  )
  expect_error(
    whep::build_gridded_livestock(
      dplyr::mutate(fix$livestock_data, polity_code = "   "),
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid
    ),
    class = "whep_polity_key"
  )

  # level_polity_code on livestock_data or on country_grid under level = 0L aborts
  expect_error(
    whep::build_gridded_livestock(
      dplyr::mutate(fix$livestock_data, level_polity_code = "AAA-A1"),
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid
    ),
    class = "whep_polity_key"
  )
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      dplyr::mutate(fix$country_grid, level_polity_code = "AAA-A1"),
      level = 0L
    ),
    class = "whep_polity_key"
  )

  # Non-integer / NA / Inf year on native livestock_data aborts
  for (bad_yr in list(2000.5, NA_real_, Inf)) {
    expect_error(
      whep::build_gridded_livestock(
        dplyr::mutate(fix$livestock_data[1L, ], year = bad_yr),
        fix$gridded_pasture,
        fix$gridded_cropland,
        fix$country_grid
      ),
      class = "whep_polity_key"
    )
  }

  # Duplicate (polity_code, year, species_group) in livestock_data aborts
  expect_error(
    whep::build_gridded_livestock(
      dplyr::bind_rows(fix$livestock_data[1L, ], fix$livestock_data[1L, ]),
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid
    ),
    class = "whep_polity_key"
  )

  # Duplicate (polity_code, lon, lat) in native country_grid aborts
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      dplyr::bind_rows(fix$country_grid, fix$country_grid[1L, ])
    ),
    class = "whep_polity_key"
  )

  # No numeric value columns in livestock_data aborts
  expect_error(
    whep::build_gridded_livestock(
      dplyr::select(fix$livestock_data, "year", "polity_code", "species_group"),
      fix$gridded_pasture,
      fix$gridded_cropland,
      fix$country_grid
    ),
    "No numeric columns"
  )

  # Missing required columns on pasture, cropland, and country_grid abort
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      dplyr::select(fix$gridded_pasture, -"rangeland_ha"),
      fix$gridded_cropland,
      fix$country_grid
    ),
    "rangeland_ha"
  )
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      dplyr::select(fix$gridded_cropland, -"cropland_ha"),
      fix$country_grid
    ),
    "cropland_ha"
  )
  expect_error(
    whep::build_gridded_livestock(
      fix$livestock_data,
      fix$gridded_pasture,
      fix$gridded_cropland,
      dplyr::select(fix$country_grid, -"cell_area_frac")
    ),
    "cell_area_frac|share"
  )

  # NA auxiliary value column preserves NA for that group without polluting heads
  ld_na <- dplyr::mutate(
    fix$livestock_data,
    enteric_ch4_kt = dplyr::if_else(
      .data$species_group == "pigs",
      NA_real_,
      .data$enteric_ch4_kt
    )
  )
  out_na <- suppressMessages(whep::build_gridded_livestock(
    ld_na,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid
  ))
  expect_equal(sum(out_na$heads), sum(ld_na$heads), tolerance = 1e-12)
  expect_true(all(is.na(out_na$enteric_ch4_kt[out_na$species_group == "pigs"])))
  expect_equal(
    sum(out_na$enteric_ch4_kt[out_na$species_group == "cattle"]),
    10.0,
    tolerance = 1e-12
  )

  # Zero cell_area_frac on one cell puts 100% of herd on the positive-frac cell
  cg_zfrac <- dplyr::mutate(fix$country_grid, cell_area_frac = c(0, 1))
  out_zf <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data[1L, ],
    fix$gridded_pasture,
    fix$gridded_cropland,
    cg_zfrac
  ))
  expect_equal(nrow(out_zf), 1L)
  expect_equal(out_zf$lon, 0.75)
  expect_equal(out_zf$heads, 10000, tolerance = 1e-12)

  # Zero grass_npp on one country's cells warns unallocated and conserves peer
  ld_2c <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~heads,
    2000L, "AAA-1900-2025", "cattle",         5000,
    2000L, "BBB-1900-2025", "cattle",         3000
  )
  cg_2c <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    0.25, 50.25, "AAA-1900-2025",              1.0,
    0.75, 50.25, "BBB-1900-2025",              1.0
  )
  gp_z <- tibble::tribble(
    ~lon,  ~lat, ~grass_npp,
    0.25, 50.25,        400,
    0.75, 50.25,          0
  )
  expect_warning(
    out_gz <- suppressMessages(whep::build_gridded_livestock(
      ld_2c,
      fix$gridded_pasture,
      fix$gridded_cropland,
      cg_2c,
      grass_productivity = gp_z
    )),
    "BBB-1900-2025"
  )
  expect_identical(out_gz$polity_code, "AAA-1900-2025")
  expect_equal(sum(out_gz$heads), 5000, tolerance = 1e-12)

  # 0-row native livestock_data and 0-row boundary-keyed legacy livestock_data
  out_0_nat <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data[0L, ],
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid
  ))
  expect_equal(nrow(out_0_nat), 0L)

  out_0_pin <- suppressMessages(whep::build_gridded_livestock(
    livestock_data[0L, ],
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid
  ))
  expect_equal(nrow(out_0_pin), 0L)

  # Caller immutability: tibble, data.frame, and data.table grid inputs are
  # never mutated in place.
  df_ls <- as.data.frame(fix$livestock_data)
  df_cg <- as.data.frame(fix$country_grid)
  dt_gp <- data.table::as.data.table(fix$gridded_pasture)
  dt_gc <- data.table::as.data.table(fix$gridded_cropland)
  snap_ls <- serialize(df_ls, NULL)
  snap_cg <- serialize(df_cg, NULL)
  snap_gp <- serialize(dt_gp, NULL)
  snap_gc <- serialize(dt_gc, NULL)
  out_imm <- suppressMessages(whep::build_gridded_livestock(
    df_ls,
    dt_gp,
    dt_gc,
    df_cg
  ))
  expect_identical(serialize(df_ls, NULL), snap_ls)
  expect_identical(serialize(df_cg, NULL), snap_cg)
  expect_identical(serialize(dt_gp, NULL), snap_gp)
  expect_identical(serialize(dt_gc, NULL), snap_gc)
  expect_equal(
    sum(out_imm$heads),
    sum(fix$livestock_data$heads),
    tolerance = 1e-12
  )
})

test_that("spatialize_livestock private helpers handle edge cases cleanly", {
  # .slp_ls_build_lu aborts on unknown proxy type
  expect_error(
    whep:::.slp_ls_build_lu(
      "tundra",
      gridded_pasture[1L, ],
      gridded_cropland[1L, ]
    ),
    "Unknown proxy type"
  )

  # .slp_ls_sum_by_int, .slp_ls_year_index, .slp_ls_slice_year, .slp_ls_bind_rows
  expect_identical(
    whep:::.slp_ls_sum_by_int(numeric(), integer(), 3L),
    c(0, 0, 0)
  )
  expect_identical(
    whep:::.slp_ls_sum_by_int(numeric(), integer(), 0L),
    numeric(0)
  )
  expect_identical(whep:::.slp_ls_year_index(NULL), list())
  expect_identical(whep:::.slp_ls_year_index(livestock_data[0L, ]), list())
  idx <- whep:::.slp_ls_year_index(livestock_data)
  expect_equal(nrow(whep:::.slp_ls_slice_year(livestock_data, idx, "1999")), 0L)
  expect_equal(nrow(whep:::.slp_ls_bind_rows(list())), 0L)
  one_tbl <- tibble::tibble(a = 1L)
  expect_identical(whep:::.slp_ls_bind_rows(list(one_tbl)), one_tbl)
  expect_equal(
    nrow(whep:::.slp_ls_bind_rows(list(one_tbl[0L, ], one_tbl[0L, ]))),
    0L
  )

  # .allocate_livestock_to_grid handles 0-row country_data and duplicate polities
  pg <- tibble::tibble(
    polity_code = c("AAA-1900-2025", "AAA-1900-2025"),
    lon = c(0.25, 0.75),
    lat = c(50.25, 50.25),
    weight = c(300, 100)
  )
  cd_empty <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    heads = numeric()
  )
  expect_equal(
    nrow(whep:::.allocate_livestock_to_grid(cd_empty, pg, "heads")),
    0L
  )

  dup_cd <- tibble::tibble(
    year = c(2000L, 2000L),
    polity_code = c("AAA-1900-2025", "AAA-1900-2025"),
    heads = c(400, 800)
  )
  dup_out <- whep:::.allocate_livestock_to_grid(dup_cd, pg, "heads")
  expect_equal(nrow(dup_out), 4L)
  expect_equal(sum(dup_out$heads), 1200, tolerance = 1e-12)

  # .livestock_collapse_grid sums cell_area_frac and land_area_ha on duplicates
  dup_grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~cell_area_frac, ~land_area_ha, ~tag,
    0.25, 50.25, "AAA-1900-2025", 2000L,             0.4,           400, "a",
    0.25, 50.25, "AAA-1900-2025", 2000L,             0.6,           600, "b"
  )
  col_g <- whep:::.livestock_collapse_grid(dup_grid)
  expect_equal(nrow(col_g), 1L)
  expect_equal(col_g$cell_area_frac, 1.0, tolerance = 1e-12)
  expect_equal(col_g$land_area_ha, 1000, tolerance = 1e-12)

  # Mixed valued + declared-share units in depth-1 split residual by declared share
  ld_mix <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~heads,
    2010L, "AAA-1900-2100", "cattle",        10000
  )
  gp_mix <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    10.25, 40.25, 2010L,         500,             0,
    11.25, 40.25, 2010L,         500,             0,
    12.25, 40.25, 2010L,         500,             0
  )
  gc_mix <- dplyr::transmute(gp_mix, lon, lat, year, cropland_ha = 100)
  cg_mix <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~level_polity_code, ~level, ~cell_area_frac,
    10.25, 40.25, "AAA-1900-2100", "AAA-A1-1900-2100",     1L,               1,
    11.25, 40.25, "AAA-1900-2100", "AAA-A2-1900-2100",     1L,               1,
    12.25, 40.25, "AAA-1900-2100", "AAA-A3-1900-2100",     1L,               1
  )
  sh_mix <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~species_group, ~indicator_used, ~value,   ~share,
    2010L, "AAA-1900-2100", "AAA-A1-1900-2100", "cattle",       "head_count",      4000, NA_real_,
    2010L, "AAA-1900-2100", "AAA-A2-1900-2100", "cattle",       "head_count",    NA_real_,    0.25,
    2010L, "AAA-1900-2100", "AAA-A3-1900-2100", "cattle",       "head_count",    NA_real_,    0.75
  )
  out_mix <- suppressMessages(whep::build_gridded_livestock(
    ld_mix,
    gp_mix,
    gc_mix,
    cg_mix,
    admin_shares = sh_mix,
    level = 1L
  )) |>
    dplyr::arrange(.data$level_polity_code)
  expect_equal(out_mix$heads, c(4000, 1500, 4500), tolerance = 1e-12)
  expect_true(all(out_mix$allocation_level == 1L))

  # All-zero admin_shares with zero national heads falls back without warning
  sh_z <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~species_group, ~indicator_used, ~value,
    2010L, "AAA-1900-2100", "AAA-A1-1900-2100", "cattle",       "head_count",         0,
    2010L, "AAA-1900-2100", "AAA-A2-1900-2100", "cattle",       "head_count",         0
  )
  expect_no_warning(
    out_zh <- suppressMessages(whep::build_gridded_livestock(
      dplyr::mutate(ld_mix, heads = 0),
      gp_mix,
      gc_mix,
      cg_mix,
      admin_shares = sh_z,
      level = 1L
    ))
  )
  expect_equal(sum(out_zh$heads), 0)
  expect_true(all(out_zh$allocation_level == 0L))
})

test_that("build_gridded_livestock output satisfies pointblank invariants", {
  testthat::skip_if_not_installed("pointblank")

  fix <- .sl_nat_fixture()
  out <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid
  ))

  pointblank::expect_col_exists(
    out,
    c(
      "year",
      "species_group",
      "polity_code",
      "lon",
      "lat",
      "heads",
      "enteric_ch4_kt",
      "manure_n_mg",
      "method_livestock_proxy"
    )
  )
  pointblank::expect_col_vals_not_null(
    out,
    c("year", "species_group", "polity_code", "lon", "lat", "heads")
  )
  pointblank::expect_col_vals_gte(
    out,
    c("heads", "enteric_ch4_kt", "manure_n_mg"),
    0
  )
  pointblank::expect_col_vals_in_set(
    out,
    "method_livestock_proxy",
    c("luh2_area", "luh2_grass", "glw3", "glw3_da", "glw3_aw")
  )
})

# -- Regression guards for 0-row schema, level-1 provenance, and DT inputs ----

test_that("0-row livestock_data returns properly typed empty schema in native and legacy modes", {
  fix <- .sl_nat_fixture()

  # 1. Native level = 0L matches 1-row output schema exactly
  ref_nat <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data[1L, ],
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid
  ))
  out_0_nat <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data[0L, ],
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid
  ))
  expect_equal(nrow(out_0_nat), 0L)
  expect_identical(names(out_0_nat), names(ref_nat))
  expect_identical(
    vapply(out_0_nat, typeof, character(1L)),
    vapply(ref_nat, typeof, character(1L))
  )

  # 2. Native level = 1L matches 1-row depth-1 output schema exactly
  cg_d1 <- dplyr::mutate(
    fix$country_grid,
    level_polity_code = c("AAA-A1-1900-2025", "AAA-A2-1900-2025"),
    level = 1L
  )
  sh_d1 <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~species_group, ~indicator_used, ~value,
    2000L, "AAA-1900-2025", "AAA-A1-1900-2025", "cattle",       "head_count",      6000,
    2000L, "AAA-1900-2025", "AAA-A2-1900-2025", "cattle",       "head_count",      4000
  )
  ref_d1 <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data[1L, ],
    fix$gridded_pasture,
    fix$gridded_cropland,
    cg_d1,
    admin_shares = sh_d1,
    level = 1L
  ))
  out_0_d1 <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data[0L, ],
    fix$gridded_pasture,
    fix$gridded_cropland,
    cg_d1,
    admin_shares = sh_d1,
    level = 1L
  ))
  expect_equal(nrow(out_0_d1), 0L)
  expect_identical(names(out_0_d1), names(ref_d1))
  expect_identical(
    vapply(out_0_d1, typeof, character(1L)),
    vapply(ref_d1, typeof, character(1L))
  )

  # 3. Legacy level = 0L under both area_key = "grid" and "polity_area"
  ref_leg_grid <- suppressMessages(whep::build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid,
    area_key = "grid"
  ))
  expect_no_warning(
    out_0_leg_grid <- suppressMessages(whep::build_gridded_livestock(
      livestock_data[0L, ],
      gridded_pasture,
      gridded_cropland,
      country_grid,
      area_key = "grid"
    ))
  )
  expect_equal(nrow(out_0_leg_grid), 0L)
  expect_identical(names(out_0_leg_grid), names(ref_leg_grid))
  expect_identical(
    vapply(out_0_leg_grid, typeof, character(1L)),
    vapply(ref_leg_grid, typeof, character(1L))
  )

  ref_leg_bkt <- suppressMessages(whep::build_gridded_livestock(
    livestock_data,
    gridded_pasture,
    gridded_cropland,
    country_grid,
    area_key = "polity_area"
  ))
  expect_no_warning(
    out_0_leg_bkt <- suppressMessages(whep::build_gridded_livestock(
      livestock_data[0L, ],
      gridded_pasture,
      gridded_cropland,
      country_grid,
      area_key = "polity_area"
    ))
  )
  expect_equal(nrow(out_0_leg_bkt), 0L)
  expect_identical(names(out_0_leg_bkt), names(ref_leg_bkt))
  expect_identical(
    vapply(out_0_leg_bkt, typeof, character(1L)),
    vapply(ref_leg_bkt, typeof, character(1L))
  )

  # 4. Non-empty legacy filtered to 0 rows via years warns and returns schema
  expect_warning(
    out_yr_miss <- suppressMessages(whep::build_gridded_livestock(
      livestock_data,
      gridded_pasture,
      gridded_cropland,
      country_grid,
      years = 1999L
    )),
    "1999"
  )
  expect_equal(nrow(out_yr_miss), 0L)
  expect_identical(names(out_yr_miss), names(ref_leg_grid))

  # 5. Restricted provenance survives 0-row native and legacy paths
  out_0_nat_r <- suppressMessages(whep::build_gridded_livestock(
    whep:::.mark_restricted_derived(fix$livestock_data[0L, ]),
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid
  ))
  out_0_leg_r <- suppressMessages(whep::build_gridded_livestock(
    whep:::.mark_restricted_derived(livestock_data[0L, ]),
    gridded_pasture,
    gridded_cropland,
    country_grid
  ))
  expect_identical(whep::whep_data_access(out_0_nat_r), "restricted")
  expect_identical(whep::whep_data_access(out_0_leg_r), "restricted")
})

test_that("level = 1L propagates restricted provenance when admin_shares is loaded internally", {
  fix <- .sl_nat_fixture()
  cg_d1 <- dplyr::mutate(
    fix$country_grid,
    level_polity_code = c("AAA-A1-1900-2025", "AAA-A2-1900-2025"),
    level = 1L
  )
  sh_base <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~species_group, ~indicator_used, ~value,
    2000L, "AAA-1900-2025", "AAA-A1-1900-2025", "cattle",       "head_count",      6000,
    2000L, "AAA-1900-2025", "AAA-A2-1900-2025", "cattle",       "head_count",      4000
  )

  # 1. Public internal admin_shares remains unmarked and publishable
  out_pub <- testthat::with_mocked_bindings(
    read_admin_shares = function(...) {
      list(
        shares = sh_base,
        excluded = tibble::tibble(),
        not_shipped = character()
      )
    },
    suppressMessages(whep::build_gridded_livestock(
      fix$livestock_data[1L, ],
      fix$gridded_pasture,
      fix$gridded_cropland,
      cg_d1,
      admin_shares = NULL,
      level = 1L
    ))
  )
  expect_identical(whep::whep_data_access(out_pub), "unknown")
  expect_no_error(whep::whep_assert_publishable(out_pub))

  # 2. Class-marked restricted shares loaded via read_admin_shares() (native)
  sh_cls <- whep:::.mark_restricted_derived(sh_base)
  out_cls <- testthat::with_mocked_bindings(
    read_admin_shares = function(...) {
      list(
        shares = sh_cls,
        excluded = tibble::tibble(),
        not_shipped = character()
      )
    },
    suppressMessages(whep::build_gridded_livestock(
      fix$livestock_data[1L, ],
      fix$gridded_pasture,
      fix$gridded_cropland,
      cg_d1,
      admin_shares = NULL,
      level = 1L
    ))
  )
  expect_identical(whep::whep_data_access(out_cls), "restricted")
  expect_error(
    whep::whep_assert_publishable(out_cls),
    class = "whep_restricted_publish"
  )

  # 3. Column-marked data_access = "restricted" shares loaded internally (native)
  sh_col <- dplyr::mutate(sh_base, data_access = "restricted")
  out_col <- testthat::with_mocked_bindings(
    read_admin_shares = function(...) {
      list(
        shares = sh_col,
        excluded = tibble::tibble(),
        not_shipped = character()
      )
    },
    suppressMessages(whep::build_gridded_livestock(
      fix$livestock_data[1L, ],
      fix$gridded_pasture,
      fix$gridded_cropland,
      cg_d1,
      admin_shares = NULL,
      level = 1L
    ))
  )
  expect_identical(whep::whep_data_access(out_col), "restricted")
  expect_error(
    whep::whep_assert_publishable(out_col),
    class = "whep_restricted_publish"
  )

  # 4. Restricted shares whose year does not match (empty-proto return) still taint
  sh_other_yr <- dplyr::mutate(sh_cls, year = 1995L)
  out_miss <- testthat::with_mocked_bindings(
    read_admin_shares = function(...) {
      list(
        shares = sh_other_yr,
        excluded = tibble::tibble(),
        not_shipped = character()
      )
    },
    suppressMessages(whep::build_gridded_livestock(
      fix$livestock_data[1L, ],
      fix$gridded_pasture,
      fix$gridded_cropland,
      cg_d1,
      admin_shares = NULL,
      level = 1L
    ))
  )
  expect_identical(whep::whep_data_access(out_miss), "restricted")

  # 5. Legacy mode with admin_shares = NULL loading restricted shares
  cg_leg_d1 <- dplyr::mutate(
    country_grid,
    level_polity_code = paste0(
      "U-",
      .data$area_code,
      "-",
      seq_len(nrow(country_grid))
    ),
    level = 1L
  )
  sh_leg_r <- whep:::.mark_restricted_derived(tibble::tribble(
    ~year, ~area_code, ~level_polity_code, ~species_group, ~indicator_used, ~value,
    2000L,         1L, "U-1-1",            "cattle",       "head_count",      5000,
    2000L,         1L, "U-1-2",            "cattle",       "head_count",      5000
  ))
  out_leg_d1 <- testthat::with_mocked_bindings(
    read_admin_shares = function(...) {
      list(
        shares = sh_leg_r,
        excluded = tibble::tibble(),
        not_shipped = character()
      )
    },
    suppressMessages(whep::build_gridded_livestock(
      livestock_data,
      gridded_pasture,
      gridded_cropland,
      cg_leg_d1,
      admin_shares = NULL,
      level = 1L
    ))
  )
  expect_identical(whep::whep_data_access(out_leg_d1), "restricted")
  expect_error(
    whep::whep_assert_publishable(out_leg_d1),
    class = "whep_restricted_publish"
  )

  # 6. Column-only data_access = "restricted" on livestock_data survives remap summarise
  ls_1961_col <- tibble::tribble(
    ~year, ~polity_code,    ~species_group, ~heads, ~data_access,
    1961L, "BDI-1922-1962", "cattle",         1200, "restricted",
    1961L, "RWA-1922-1962", "cattle",          800, "restricted"
  )
  cg_1961 <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~cell_area_frac,
    29.75, -2.25, "RWB-1922-1962", 1961L,               1
  )
  p_1961 <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    29.75, -2.25, 1961L,         500,           100
  )
  c_1961 <- dplyr::transmute(p_1961, lon, lat, year, cropland_ha = 300)
  out_remap_col <- suppressMessages(whep::build_gridded_livestock(
    ls_1961_col,
    p_1961,
    c_1961,
    cg_1961
  ))
  expect_identical(whep::whep_data_access(out_remap_col), "restricted")
})

test_that("data.table inputs match tibble outputs without mutating or leaking DT attributes", {
  fix <- .sl_nat_fixture()
  sp <- tibble::tribble(
    ~species_group, ~spatial_proxy,
    "cattle",       "pasture",
    "camels",       "rangeland",
    "pigs",         "cropland",
    "other",        "mixed"
  )
  mp <- tibble::tribble(
    ~lon,  ~lat, ~manure_intensity,
    0.25, 50.25,               1.0,
    0.75, 50.25,               0.5
  )
  gp <- tibble::tribble(
    ~lon,  ~lat, ~grass_npp,
    0.25, 50.25,        300,
    0.75, 50.25,        200
  )

  ref <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data,
    fix$gridded_pasture,
    fix$gridded_cropland,
    fix$country_grid,
    species_proxy = sp,
    manure_pattern = mp,
    grass_productivity = gp
  ))

  # 1. Unkeyed data.table for all inputs in native mode
  dt_ls <- data.table::as.data.table(fix$livestock_data)
  dt_gp <- data.table::as.data.table(fix$gridded_pasture)
  dt_gc <- data.table::as.data.table(fix$gridded_cropland)
  dt_cg <- data.table::as.data.table(fix$country_grid)
  dt_sp <- data.table::as.data.table(sp)
  dt_mp <- data.table::as.data.table(mp)
  dt_gr <- data.table::as.data.table(gp)

  snap_ls <- serialize(dt_ls, NULL)
  snap_cg <- serialize(dt_cg, NULL)
  out_dt <- suppressMessages(whep::build_gridded_livestock(
    dt_ls,
    dt_gp,
    dt_gc,
    dt_cg,
    species_proxy = dt_sp,
    manure_pattern = dt_mp,
    grass_productivity = dt_gr
  ))
  expect_identical(out_dt, ref)
  expect_false(data.table::is.data.table(out_dt))
  expect_setequal(names(attributes(out_dt)), c("names", "row.names", "class"))
  expect_identical(serialize(dt_ls, NULL), snap_ls)
  expect_identical(serialize(dt_cg, NULL), snap_cg)

  # 2. Keyed + indexed data.table inputs: identical result, zero DT attrs leaked
  dt_ls_k <- data.table::copy(dt_ls)
  data.table::setkey(dt_ls_k, polity_code)
  data.table::setindex(dt_ls_k, species_group)
  dt_cg_k <- data.table::copy(dt_cg)
  data.table::setkey(dt_cg_k, polity_code)
  data.table::setindex(dt_cg_k, lon)

  out_dt_k <- suppressMessages(whep::build_gridded_livestock(
    dt_ls_k,
    dt_gp,
    dt_gc,
    dt_cg_k,
    species_proxy = dt_sp,
    manure_pattern = dt_mp,
    grass_productivity = dt_gr
  ))
  expect_identical(out_dt_k, ref)
  expect_setequal(names(attributes(out_dt_k)), c("names", "row.names", "class"))

  # 3. Keyed data.table with duplicate keys still aborts with whep_polity_key
  dt_dup_k <- data.table::as.data.table(
    dplyr::bind_rows(fix$livestock_data[1L, ], fix$livestock_data[1L, ])
  )
  data.table::setkey(dt_dup_k, polity_code)
  expect_error(
    whep::build_gridded_livestock(
      dt_dup_k,
      dt_gp,
      dt_gc,
      dt_cg
    ),
    class = "whep_polity_key"
  )

  # 4. Restricted keyed data.table preserves restricted mark with zero DT attrs
  dt_ls_r <- whep:::.mark_restricted_derived(data.table::copy(dt_ls_k))
  out_dt_r <- suppressMessages(whep::build_gridded_livestock(
    dt_ls_r,
    dt_gp,
    dt_gc,
    dt_cg_k
  ))
  expect_identical(whep::whep_data_access(out_dt_r), "restricted")
  expect_false(any(
    c(".internal.selfref", "sorted", "index") %in% names(attributes(out_dt_r))
  ))

  # 5. Depth-1 level = 1L with data.table livestock_data, country_grid, admin_shares
  cg_d1 <- dplyr::mutate(
    fix$country_grid,
    level_polity_code = c("AAA-A1-1900-2025", "AAA-A2-1900-2025"),
    level = 1L
  )
  sh_d1 <- tibble::tribble(
    ~year, ~polity_code,    ~level_polity_code, ~species_group, ~indicator_used, ~value,
    2000L, "AAA-1900-2025", "AAA-A1-1900-2025", "cattle",       "head_count",      6000,
    2000L, "AAA-1900-2025", "AAA-A2-1900-2025", "cattle",       "head_count",      4000
  )
  ref_d1 <- suppressMessages(whep::build_gridded_livestock(
    fix$livestock_data[1L, ],
    fix$gridded_pasture,
    fix$gridded_cropland,
    cg_d1,
    admin_shares = sh_d1,
    level = 1L
  ))
  out_dt_d1 <- suppressMessages(whep::build_gridded_livestock(
    data.table::as.data.table(fix$livestock_data[1L, ]),
    dt_gp,
    dt_gc,
    data.table::as.data.table(cg_d1),
    admin_shares = data.table::as.data.table(sh_d1),
    level = 1L
  ))
  expect_identical(out_dt_d1, ref_d1)
  expect_setequal(
    names(attributes(out_dt_d1)),
    c("names", "row.names", "class")
  )

  # 6. Direct private helper calls with unkeyed data.table inputs do not crash
  dup_grid_dt <- data.table::data.table(
    lon = c(0.25, 0.25),
    lat = c(50.25, 50.25),
    polity_code = c("AAA-1900-2025", "AAA-1900-2025"),
    year = c(2000L, 2000L),
    cell_area_frac = c(0.4, 0.6)
  )
  col_dt <- whep:::.livestock_collapse_grid(dup_grid_dt)
  expect_equal(nrow(col_dt), 1L)
  expect_equal(col_dt$cell_area_frac, 1.0, tolerance = 1e-12)
  expect_false(data.table::is.data.table(col_dt))

  expect_no_error(whep:::.check_livestock_polity_keys(dt_ls, dt_cg, "grid"))
  expect_no_error(whep:::.check_livestock_polity_grid(dt_ls, dt_cg))
  sh_dt <- data.table::data.table(
    year = c(2000L, 2000L),
    polity_code = c("AAA-1900-2025", "AAA-1900-2025"),
    level_polity_code = c("AAA-A1-1900-2025", "AAA-A2-1900-2025"),
    species_group = c("cattle", "cattle"),
    value = c(100, 200),
    share_reported = c(NA_real_, NA_real_)
  )
  expect_no_error(whep:::.resolve_livestock_sources(sh_dt))
  expect_no_error(whep:::.check_livestock_shares_key(sh_dt))
})
