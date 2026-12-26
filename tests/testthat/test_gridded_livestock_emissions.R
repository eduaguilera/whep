# test_gridded_livestock_emissions.R ------------------------------------------

# Two cells of one country either side of the 18 degC Temperate/Warm cut, so the
# gridded run and a run on the country's head-weighted mean temperature cannot
# agree by construction.
.grid_fixture <- function() {
  tibble::tribble(
    ~lon,   ~lat, ~year, ~polity_code,    ~species_group, ~heads,
    ~milk_yield_kg_day,
    34.25, -0.25, 1961L, "SLE-1961-2025",     "cattle_dairy", 120000, 5,
    34.75,  0.25, 1961L, "SLE-1961-2025",     "cattle_dairy",  80000, 5,
    34.25, -0.25, 1961L, "SLE-1961-2025", "cattle_non_dairy",  50000, NA
  )
}

# The realised milk yield as the national production table carries it: 1.825
# tonnes per cow and year is 5 kg per day.
.milk_heads_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,   ~value, ~live_anim_code,
    ~item_prod_code,
    1961L, "SLE-1961-2025", 960L, "heads", 1000, NA_character_, "960",
    1961L, "SLE-1961-2025", 960L, "t_head", 1.825, "960", "882"
  )
}

.climate_fixture <- function() {
  tibble::tribble(
    ~lon,   ~lat, ~year, ~mean_annual_temp_c, ~climate_zone,
    34.25, -0.25, 1961L,                21.1,        "Warm",
    34.75,  0.25, 1961L,                17.4,   "Temperate"
  ) |>
    dplyr::mutate(method_climate_zone = "cru_ts_annual")
}

# Cell-grain feed intake: the warm cell's dairy herd eats concentrates, the cool
# cell's eats grass, and the non-dairy herd eats straw.
.intake_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~sub_territory, ~live_anim_code, ~item_cbs_code,
    ~intake_dry_matter,
    1961L, "SLE-1961-2025", "34.25_-0.25",  960L,            2555L,
    9000,
    1961L, "SLE-1961-2025", "34.75_0.25",   960L,            3000L,
    9000,
    1961L, "SLE-1961-2025", "34.25_-0.25",  961L,            2106L,
    4000
  )
}

# livestock_emissions_to_kt ---------------------------------------------------

testthat::test_that("the kilogram to kilotonne factor is exactly 1e6", {
  result <- tibble::tibble(
    enteric_ch4_tier1 = 8e7,
    manure_ch4_tier1 = 1e7,
    manure_n2o_total = 5e5
  ) |>
    whep::livestock_emissions_to_kt(tier = 1)

  testthat::expect_equal(result$enteric_ch4_kt, 80)
  testthat::expect_equal(result$manure_ch4_kt, 10)
  testthat::expect_equal(result$manure_n2o_kt, 0.5)
})

testthat::test_that("the bridge reads the requested tier's columns", {
  result <- tibble::tibble(
    enteric_ch4_tier2 = 2e6,
    manure_ch4_tier2 = 1e6,
    manure_n2o_total = 1e6
  ) |>
    whep::livestock_emissions_to_kt(tier = 2)

  testthat::expect_equal(result$enteric_ch4_kt, 2)
})

testthat::test_that("a missing kilogram column aborts instead of zeroing", {
  testthat::expect_error(
    whep::livestock_emissions_to_kt(
      tibble::tibble(enteric_ch4_tier1 = 1e6),
      tier = 1
    ),
    "manure_ch4_tier1"
  )
})

# build_gridded_livestock_emissions -------------------------------------------

testthat::test_that("the example fixture matches the documented contract", {
  testthat::skip_if_not_installed("pointblank")
  result <- whep::build_gridded_livestock_emissions(example = TRUE)

  result |>
    pointblank::expect_col_exists(
      c(
        "year",
        "polity_code",
        "lon",
        "lat",
        "species",
        "species_group",
        "heads",
        "enteric_ch4_kt",
        "manure_ch4_kt",
        "manure_n2o_kt",
        "enteric_ch4_national_kt",
        "manure_ch4_national_kt",
        "manure_n2o_national_kt",
        "divergence_enteric_ch4",
        "divergence_manure_ch4",
        "divergence_manure_n2o",
        "climate_zone",
        "diet_quality",
        "method_species",
        "method_climate_zone",
        "method_diet"
      )
    )
})

testthat::test_that("the example fixture is what the function actually emits", {
  # The contract test above asserts only that columns EXIST, so a fixture whose
  # numbers drift away from the code passes it. That happened: the shipped
  # `manure_n2o_kt` was generated under the flat pasture EF3 and survived the
  # rebase onto whep#1019's weighted path, leaving the pkgdown reference page
  # 23.4% high on the one quantity this branch is about. Assert the values, so
  # the next coefficient change breaks the fixture instead of the example.
  #
  # Inputs are the example's OWN, not `.grid_fixture()`, which uses a different
  # country, different cells and different temperatures.
  herd <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code,    ~species_group,     ~heads, ~milk_yield_kg_day,
    34.25, -0.25, 1961L, "KEN-1926-1963", "cattle_dairy",     120000, 5,
    35.25,  0.75, 1961L, "KEN-1926-1963", "cattle_dairy",      80000, 5,
    34.25, -0.25, 1961L, "KEN-1926-1963", "cattle_non_dairy",  50000, NA
  )
  climate <- tibble::tribble(
    ~lon, ~lat, ~year, ~mean_annual_temp_c, ~climate_zone,
    34.25, -0.25, 1961L, 22.51667, "Warm",
    35.25, 0.75, 1961L, 16.97500, "Temperate"
  ) |>
    dplyr::mutate(method_climate_zone = "cru_ts_annual")

  fixture <- whep::build_gridded_livestock_emissions(example = TRUE)
  live <- whep::build_gridded_livestock_emissions(
    herd,
    method_diet = "uniform_medium",
    data = list(cell_climate = climate)
  )

  for (col in c("enteric_ch4_kt", "manure_ch4_kt", "manure_n2o_kt")) {
    testthat::expect_equal(fixture[[col]], live[[col]], tolerance = 1e-6)
  }
  testthat::expect_equal(fixture$method_manure_ch4, live$method_manure_ch4)
  testthat::expect_equal(fixture$method_manure_n2o, live$method_manure_n2o)
  testthat::expect_equal(fixture$method_species, live$method_species)
  testthat::expect_equal(fixture$species_group, live$species_group)
})

testthat::test_that("options reach the manure kernel from the cells", {
  # whep#1022 makes `mcf_source` a user choice, and whep#1042 made this the
  # default Tier 2 entry point -- so an option that does not reach the kernel
  # from here is an option the default path cannot exercise. Asserted on the
  # kernel's own output, not just on acceptance of the argument.
  run <- function(src) {
    whep::build_gridded_livestock_emissions(
      .grid_fixture(),
      method_diet = "uniform_medium",
      options = list(mcf_source = src),
      data = list(cell_climate = .climate_fixture())
    ) |>
      dplyr::arrange(lon, lat, species)
  }
  shipped <- run("as_shipped")
  refined <- run("ipcc_2019")

  testthat::expect_true(all(
    shipped$method_manure_ch4 ==
      "IPCC_2019_Tier2; climate_from_data; mcf_as_shipped"
  ))
  testthat::expect_true(all(
    refined$method_manure_ch4 ==
      "IPCC_2019_Tier2; climate_from_data; mcf_ipcc_2019; pasture_bo_paired"
  ))
  # The table actually bites: manure CH4 moves, and only manure CH4.
  testthat::expect_false(isTRUE(all.equal(
    shipped$manure_ch4_kt,
    refined$manure_ch4_kt
  )))
  testthat::expect_equal(shipped$enteric_ch4_kt, refined$enteric_ch4_kt)
  testthat::expect_equal(shipped$manure_n2o_kt, refined$manure_n2o_kt)
  # The default is the Refinement, so asking for it changes nothing.
  testthat::expect_equal(
    whep::build_gridded_livestock_emissions(
      .grid_fixture(),
      method_diet = "uniform_medium",
      data = list(cell_climate = .climate_fixture())
    ) |>
      dplyr::arrange(lon, lat, species),
    refined
  )
})

testthat::test_that("an unknown option aborts before the climate join", {
  # Validated at the entry point, so a misspelled option is a fast error rather
  # than a silently ignored argument.
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(
      .grid_fixture(),
      method_diet = "uniform_medium",
      options = list(mcf_sauce = "ipcc_2019"),
      data = list(cell_climate = .climate_fixture())
    )
  )
})

testthat::test_that("emissions are per cell and positive", {
  result <- whep::build_gridded_livestock_emissions(
    .grid_fixture(),
    method_diet = "uniform_medium",
    data = list(cell_climate = .climate_fixture())
  )

  testthat::expect_equal(nrow(result), 3L)
  testthat::expect_true(all(result$enteric_ch4_kt > 0))
  testthat::expect_true(all(result$manure_ch4_kt > 0))
  testthat::expect_true(all(result$manure_n2o_kt > 0))
})

testthat::test_that("a cell's climate zone reaches its manure CH4", {
  result <- whep::build_gridded_livestock_emissions(
    .grid_fixture(),
    method_diet = "uniform_medium",
    data = list(cell_climate = .climate_fixture())
  )

  dairy <- result |>
    dplyr::filter(species == "Cattle, dairy") |>
    dplyr::mutate(per_head = manure_ch4_kt / heads)

  # Same species, same diet, same head basis: the only difference between the
  # two cells is the climate zone, so their per-head manure CH4 must differ.
  testthat::expect_false(isTRUE(all.equal(
    dairy$per_head[dairy$climate_zone == "Warm"],
    dairy$per_head[dairy$climate_zone == "Temperate"]
  )))
})

testthat::test_that("the national grain is emitted beside the gridded one", {
  result <- whep::build_gridded_livestock_emissions(
    .grid_fixture(),
    method_diet = "uniform_medium",
    data = list(cell_climate = .climate_fixture())
  )

  dairy <- dplyr::filter(result, species == "Cattle, dairy")
  # Two cells in different zones cannot reproduce a single national-mean zone.
  testthat::expect_false(isTRUE(all.equal(
    sum(dairy$manure_ch4_kt),
    sum(dairy$manure_ch4_national_kt)
  )))
  # And the rescaled column is exactly the national run spread over the cells.
  testthat::expect_equal(
    sum(dairy$manure_ch4_national_kt) * dairy$divergence_manure_ch4[1],
    sum(dairy$manure_ch4_kt)
  )
})

testthat::test_that("the divergence ratio is per country, not global", {
  result <- whep::build_gridded_livestock_emissions(
    .grid_fixture(),
    method_diet = "uniform_medium",
    data = list(cell_climate = .climate_fixture())
  )

  # The single-cell non-dairy herd cannot diverge; the two-cell dairy herd does.
  ratios <- result |>
    dplyr::distinct(species, divergence_manure_ch4)
  testthat::expect_equal(
    ratios$divergence_manure_ch4[ratios$species == "Cattle, non-dairy"],
    1
  )
  testthat::expect_false(isTRUE(all.equal(
    ratios$divergence_manure_ch4[ratios$species == "Cattle, dairy"],
    1
  )))
})

testthat::test_that("a cell with no climate row aborts under refuse", {
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(
      .grid_fixture(),
      method_diet = "uniform_medium",
      method_climate_gap = "refuse",
      data = list(cell_climate = dplyr::slice(.climate_fixture(), 1))
    ),
    class = "whep_cell_climate_missing"
  )
})

# Cells the CRU land mask does not cover (whep#1126) ---------------------------

# The first fixture cell's climate only. The second cell is its diagonal
# neighbour, so it is a land-mask gap, not a coverage error.
.one_cell_climate <- function() {
  dplyr::slice(.climate_fixture(), 1)
}

testthat::test_that("a gap cell takes its nearest CRU cell, stamped", {
  testthat::expect_message(
    result <- whep::build_gridded_livestock_emissions(
      .grid_fixture(),
      method_diet = "uniform_medium",
      data = list(cell_climate = .one_cell_climate())
    ),
    "nearest"
  )

  gap <- dplyr::filter(result, lon == 34.75, lat == 0.25)
  testthat::expect_equal(unique(gap$mean_annual_temp_c), 21.1)
  testthat::expect_equal(unique(gap$climate_zone), "Warm")
  testthat::expect_equal(
    unique(gap$method_climate_zone),
    "nearest_cell; cru_ts_annual"
  )
  measured <- dplyr::filter(result, lon == 34.25)
  testthat::expect_equal(
    unique(measured$method_climate_zone),
    "cru_ts_annual"
  )
  testthat::expect_equal(sum(result$heads), sum(.grid_fixture()$heads))
  testthat::expect_false(anyNA(result$enteric_ch4_kt))
})

testthat::test_that("equidistant nearest cells are averaged", {
  # Donors one cell east and one cell west of the gap, the same distance
  # away. The southern and diagonal donors are farther (a degree of
  # longitude is shorter than one of latitude at 45N) and must not enter.
  climate <- tibble::tribble(
    ~lon,  ~lat, ~year, ~mean_annual_temp_c,
    11.25, 45.75, 2000L,                 9.0,
    10.25, 45.75, 2000L,                13.0,
    10.75, 45.25, 2000L,                30.0,
    10.25, 45.25, 2000L,                 0.0
  ) |>
    dplyr::mutate(
      climate_zone = whep:::.climate_zone_from_mat(mean_annual_temp_c),
      method_climate_zone = "cru_ts_annual"
    )
  cells <- tibble::tibble(lon = 10.75, lat = 45.75, year = 2000L, heads = 1)

  filled <- whep:::.fill_climate_gaps(cells, climate)

  testthat::expect_equal(filled$mean_annual_temp_c, 11)
  testthat::expect_equal(filled$climate_zone, "Temperate")
  testthat::expect_equal(
    filled$method_climate_zone,
    "nearest_cell; cru_ts_annual"
  )
})

testthat::test_that("the nearest-cell search wraps the antimeridian", {
  climate <- tibble::tibble(
    lon = -179.75,
    lat = 60.25,
    year = 2000L,
    mean_annual_temp_c = -5,
    climate_zone = "Cool",
    method_climate_zone = "cru_ts_annual"
  )
  cells <- tibble::tibble(lon = 179.75, lat = 60.25, year = 2000L, heads = 1)

  filled <- whep:::.fill_climate_gaps(cells, climate)

  testthat::expect_equal(filled$mean_annual_temp_c, -5)
})

testthat::test_that("a gap with no CRU neighbour still aborts", {
  # A neighbour in another year does not count: the climate table must
  # cover the herd's years, and a missing year is a coverage error.
  climate <- .one_cell_climate() |>
    dplyr::mutate(year = 1962L)

  testthat::expect_error(
    whep::build_gridded_livestock_emissions(
      .grid_fixture(),
      method_diet = "uniform_medium",
      data = list(cell_climate = climate)
    ),
    class = "whep_cell_climate_missing"
  )
})

testthat::test_that("drop removes gap rows and names the head count", {
  testthat::expect_warning(
    result <- whep::build_gridded_livestock_emissions(
      .grid_fixture(),
      method_diet = "uniform_medium",
      method_climate_gap = "drop",
      data = list(cell_climate = .one_cell_climate())
    ),
    "80000"
  )

  testthat::expect_false(any(result$lon == 34.75))
  testthat::expect_equal(sum(result$heads), 170000)
})

testthat::test_that("an unknown climate-gap method aborts", {
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(
      .grid_fixture(),
      method_climate_gap = "temperate"
    ),
    "method_climate_gap"
  )
})

# Aggregate species groups (whep#1126) ----------------------------------------

# The country reports three sheep for every goat, and a row that is not a head
# count, which must not enter the mix.
.species_heads_fixture <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code,   ~unit, ~value,
    1961L, "SLE-1961-2025",           976L, "heads",    300,
    1961L, "SLE-1961-2025",          1016L, "heads",    100,
    1961L, "SLE-1961-2025",          1016L, "tonnes",  9999
  )
}

.sheep_goat_grid <- function() {
  dplyr::mutate(.grid_fixture(), species_group = "sheep_goats")
}

.run_split <- function(grid, heads = .species_heads_fixture(), ...) {
  whep::build_gridded_livestock_emissions(
    grid,
    method_diet = "uniform_medium",
    ...,
    data = list(cell_climate = .climate_fixture(), species_heads = heads)
  )
}

testthat::test_that("refuse still aborts on an aggregate group", {
  testthat::expect_error(
    .run_split(.sheep_goat_grid(), method_species = "refuse"),
    "more than one IPCC species"
  )
})

testthat::test_that("an aggregate group is split by the national mix", {
  result <- .run_split(.sheep_goat_grid())

  testthat::expect_setequal(result$species, c("Sheep", "Goats"))
  testthat::expect_true(all(result$method_species == "national_head_share"))
  testthat::expect_false(anyNA(result$enteric_ch4_kt))
  by_species <- result |>
    dplyr::summarise(heads = sum(heads), .by = species)
  total <- sum(.sheep_goat_grid()$heads)
  testthat::expect_equal(
    by_species$heads[by_species$species == "Sheep"],
    0.75 * total
  )
  testthat::expect_equal(
    by_species$heads[by_species$species == "Goats"],
    0.25 * total
  )
})

testthat::test_that("the split conserves every cell's head count", {
  grid <- .sheep_goat_grid()
  result <- .run_split(grid)

  per_cell <- result |>
    dplyr::summarise(heads = sum(heads), .by = c(lon, lat, year, polity_code))
  expected <- grid |>
    dplyr::summarise(heads = sum(heads), .by = c(lon, lat, year, polity_code))
  testthat::expect_equal(
    dplyr::arrange(per_cell, lon, lat)$heads,
    dplyr::arrange(expected, lon, lat)$heads
  )
})

testthat::test_that("a split herd equals the same herd supplied by species", {
  grid <- .sheep_goat_grid()
  by_hand <- dplyr::bind_rows(
    dplyr::mutate(grid, species = "Sheep", heads = heads * 0.75),
    dplyr::mutate(grid, species = "Goats", heads = heads * 0.25)
  ) |>
    dplyr::select(-species_group)

  split <- .run_split(grid) |>
    dplyr::summarise(
      dplyr::across(c(enteric_ch4_kt, manure_ch4_kt, manure_n2o_kt), sum),
      .by = species
    ) |>
    dplyr::arrange(species)
  supplied <- whep::build_gridded_livestock_emissions(
    by_hand,
    method_diet = "uniform_medium",
    data = list(cell_climate = .climate_fixture())
  ) |>
    dplyr::summarise(
      dplyr::across(c(enteric_ch4_kt, manure_ch4_kt, manure_n2o_kt), sum),
      .by = species
    ) |>
    dplyr::arrange(species)

  testthat::expect_equal(split, supplied)
  # And the split is not a relabelling: goats do not emit like sheep.
  testthat::expect_false(isTRUE(all.equal(
    split$enteric_ch4_kt[1] / 0.25,
    split$enteric_ch4_kt[2] / 0.75
  )))
})

testthat::test_that("distinct polities are never folded into a predecessor bucket", {
  # Policy 2 & Policy 3: aggregate splits match natively on (polity_code, year)
  # without falling back to retired polity_area_code buckets (such as 206).
  grid <- .sheep_goat_grid() |>
    dplyr::mutate(polity_code = "SDN-2011-2025")
  heads <- .species_heads_fixture() |>
    dplyr::mutate(polity_code = "SUD-1956-2011")
  climate <- .climate_fixture()

  testthat::expect_warning(
    result <- whep::build_gridded_livestock_emissions(
      grid,
      method_diet = "uniform_medium",
      data = list(cell_climate = climate, species_heads = heads)
    ),
    "SDN-2011-2025"
  )

  testthat::expect_true(all(
    result$method_species == "unsplit_no_national_mix"
  ))
  testthat::expect_true(all(is.na(result$enteric_ch4_kt)))
  testthat::expect_equal(sum(result$heads), sum(grid$heads))
})

testthat::test_that("a group the country reports no member of stays NA", {
  grid <- dplyr::bind_rows(
    dplyr::slice(.grid_fixture(), 1L),
    dplyr::mutate(dplyr::slice(.grid_fixture(), 2L), species_group = "equines")
  )

  testthat::expect_warning(
    result <- .run_split(grid),
    "could not be split"
  )
  unsplit <- dplyr::filter(result, species_group == "equines")
  testthat::expect_equal(nrow(unsplit), 1L)
  testthat::expect_equal(unsplit$heads, 80000)
  testthat::expect_true(is.na(unsplit$enteric_ch4_kt))
  testthat::expect_equal(unsplit$method_species, "unsplit_no_national_mix")
  testthat::expect_false(anyNA(
    result$enteric_ch4_kt[result$species_group == "cattle_dairy"]
  ))
})

testthat::test_that("a head table without the needed columns aborts", {
  testthat::expect_error(
    .run_split(
      .sheep_goat_grid(),
      heads = dplyr::select(.species_heads_fixture(), -item_cbs_code)
    ),
    "cannot split an aggregate species group"
  )
})

testthat::test_that("the head table is not read when no group is aggregate", {
  # A NULL `species_heads` would fall back to the production pins; a
  # single-species grid must never reach that read.
  testthat::local_mocked_bindings(
    .read_species_heads = function(...) stop("read species heads")
  )
  result <- whep::build_gridded_livestock_emissions(
    .grid_fixture(),
    method_diet = "uniform_medium",
    data = list(cell_climate = .climate_fixture())
  )
  testthat::expect_true(all(result$method_species == "one_to_one"))
})

testthat::test_that("every spatializer group is either mapped or split", {
  # The split reads its members from the mapping the spatializer groups with;
  # a group added there must land in one of the two paths, not neither.
  members <- whep:::.livestock_group_members()
  mapping <- readr::read_csv(
    system.file("extdata", "livestock_mapping.csv", package = "whep"),
    show_col_types = FALSE
  )
  testthat::expect_setequal(members$item_cbs_code, mapping$item_code)
  testthat::expect_false(anyNA(members$species))
  aggregates <- setdiff(
    unique(mapping$species_group),
    whep:::.gridded_species_map()$species_group
  )
  testthat::expect_setequal(
    aggregates,
    c("sheep_goats", "equines", "poultry", "other")
  )
})

testthat::test_that("the default diet rung is per_cell_feed on a split herd", {
  # whep#1126: the default rung must key a split species onto its own feed.
  intake <- tibble::tribble(
    ~year, ~polity_code,    ~sub_territory, ~live_anim_code, ~item_cbs_code,
    ~intake_dry_matter,
    1961L, "SLE-1961-2025", "34.25_-0.25",  976L,            2555L,
    9000,
    1961L, "SLE-1961-2025", "34.25_-0.25",  1016L,           2106L,
    9000,
    1961L, "SLE-1961-2025", "34.75_0.25",   976L,            3000L,
    9000,
    1961L, "SLE-1961-2025", "34.75_0.25",   1016L,           3000L,
    9000
  )
  result <- whep::build_gridded_livestock_emissions(
    .sheep_goat_grid(),
    data = list(
      cell_climate = .climate_fixture(),
      feed_intake = intake,
      species_heads = .species_heads_fixture()
    )
  )

  testthat::expect_true(all(result$method_diet == "per_cell_feed"))
  warm <- dplyr::filter(result, lon == 34.25)
  testthat::expect_equal(
    unique(warm$diet_quality[warm$species == "Sheep"]),
    "High"
  )
  testthat::expect_equal(
    unique(warm$diet_quality[warm$species == "Goats"]),
    "Low"
  )
})

testthat::test_that("zero-head cells are dropped before weighting", {
  grid <- dplyr::bind_rows(
    .grid_fixture(),
    tibble::tibble(
      lon = 34.75,
      lat = 0.25,
      year = 1961L,
      polity_code = "SLE-1961-2025",
      species_group = "cattle_non_dairy",
      heads = 0
    )
  )

  result <- whep::build_gridded_livestock_emissions(
    grid,
    method_diet = "uniform_medium",
    data = list(cell_climate = .climate_fixture())
  )

  testthat::expect_equal(nrow(result), 3L)
})

testthat::test_that("a missing head column aborts", {
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(
      dplyr::select(.grid_fixture(), -heads),
      method_diet = "uniform_medium",
      data = list(cell_climate = .climate_fixture())
    ),
    "heads"
  )
})

# Diet ladder -----------------------------------------------------------------

testthat::test_that("the diet method used is recorded per row", {
  result <- whep::build_gridded_livestock_emissions(
    .grid_fixture(),
    method_diet = "per_cell_feed",
    data = list(
      cell_climate = .climate_fixture(),
      feed_intake = .intake_fixture()
    )
  )

  testthat::expect_true(all(result$method_diet == "per_cell_feed"))
})

testthat::test_that("the cell's own feed mix sets the cell's diet", {
  result <- whep::build_gridded_livestock_emissions(
    .grid_fixture(),
    method_diet = "per_cell_feed",
    data = list(
      cell_climate = .climate_fixture(),
      feed_intake = .intake_fixture()
    )
  )

  diets <- result |>
    dplyr::select(species, lon, diet_quality)
  # Concentrate-fed dairy cell -> High; grass-fed dairy cell -> Medium;
  # straw-fed non-dairy -> Low.
  testthat::expect_setequal(diets$diet_quality, c("High", "Medium", "Low"))
})

testthat::test_that("a cell with no classifiable feed falls to the nation", {
  intake <- dplyr::filter(.intake_fixture(), sub_territory != "34.75_0.25")

  result <- whep::build_gridded_livestock_emissions(
    .grid_fixture(),
    method_diet = "per_cell_feed",
    data = list(
      cell_climate = .climate_fixture(),
      feed_intake = intake
    )
  )

  fallen <- dplyr::filter(result, lon == 34.75)
  testthat::expect_equal(fallen$method_diet, "national_feed")
  testthat::expect_true(all(
    result$method_diet[result$lon == 34.25] == "per_cell_feed"
  ))
})

testthat::test_that("uniform_medium is never selected implicitly", {
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(
      .grid_fixture(),
      method_diet = "per_cell_feed",
      data = list(cell_climate = .climate_fixture())
    ),
    "feed-intake table"
  )
})

testthat::test_that("an unresolvable diet aborts instead of becoming Medium", {
  # Scavenging carries no digestible-energy anchor, so nothing can be derived
  # from it at either grain.
  intake <- .intake_fixture() |>
    dplyr::mutate(item_cbs_code = 3500L)

  testthat::expect_error(
    whep::build_gridded_livestock_emissions(
      .grid_fixture(),
      method_diet = "per_cell_feed",
      data = list(
        cell_climate = .climate_fixture(),
        feed_intake = intake
      )
    ),
    "no diet"
  )
})

testthat::test_that("an unknown diet method is rejected", {
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(
      .grid_fixture(),
      method_diet = "whatever",
      data = list(cell_climate = .climate_fixture())
    )
  )
})

# .feed_quality_de_anchors / .diet_quality_from_de ----------------------------

testthat::test_that("every DE anchor comes from feed_characteristics", {
  anchors <- whep:::.feed_quality_de_anchors()

  testthat::expect_true(all(
    anchors$de_anchor_percent %in% whep::feed_characteristics$de_percent
  ))
  testthat::expect_false(anyNA(anchors$de_anchor_percent))
})

testthat::test_that("classes with no defensible DE are left unanchored", {
  anchors <- whep:::.feed_quality_de_anchors()

  testthat::expect_false(any(
    c("zoot_fixed", "scavenging", "draught", "non_feed") %in%
      anchors$feed_quality
  ))
})

testthat::test_that("DE is classified by nearest shipped anchor", {
  # feed_characteristics ships 55 / 65 / 75, so the cuts are 60 and 70.
  testthat::expect_equal(
    whep:::.diet_quality_from_de(c(55, 59.9, 60, 65, 69.9, 70, 75)),
    c("Low", "Low", "Medium", "Medium", "Medium", "High", "High")
  )
})

testthat::test_that("unanchored feed mass never drags the mean", {
  # A herd eating equal mass of straw (Low, anchored) and minerals (unanchored)
  # is a straw diet, not a half-way one.
  testthat::expect_equal(
    whep:::.anchored_mean_de(c(55, NA), c(100, 100)),
    55
  )
  testthat::expect_true(is.na(whep:::.anchored_mean_de(c(NA, NA), c(1, 1))))
})

# Coverage gaps ---------------------------------------------------------------

testthat::test_that("a species with no Tier 2 method takes Tier 1, stamped", {
  # whep#1028: pigs have no Tier 2 energy coefficients. By default they take
  # the Tier 1 factors the IPCC suggests for them, which a Tier 1 grid of the
  # same herd reproduces exactly, and every row says so.
  grid <- .grid_fixture() |>
    dplyr::mutate(species_group = "pigs")
  run <- function(tier) {
    suppressMessages(whep::build_gridded_livestock_emissions(
      grid,
      method_diet = "uniform_medium",
      tier = tier,
      data = list(cell_climate = .climate_fixture())
    ))
  }

  testthat::expect_message(
    whep::build_gridded_livestock_emissions(
      grid,
      method_diet = "uniform_medium",
      data = list(cell_climate = .climate_fixture())
    ),
    class = "whep_tier2_uncovered"
  )
  tier2 <- run(2)
  tier1 <- run(1)

  testthat::expect_false(anyNA(tier2$enteric_ch4_kt))
  testthat::expect_true(all(tier2$enteric_ch4_kt > 0))
  testthat::expect_true(all(
    startsWith(tier2$method_enteric, "IPCC_2019_Tier1;")
  ))
  testthat::expect_true(all(tier2$method_manure_ch4 == "IPCC_2019_Tier1"))
  testthat::expect_equal(sum(tier2$enteric_ch4_kt), sum(tier1$enteric_ch4_kt))
  testthat::expect_equal(sum(tier2$manure_ch4_kt), sum(tier1$manure_ch4_kt))
})

testthat::test_that("leave_na keeps an uncovered species NA, with a warning", {
  grid <- .grid_fixture() |>
    dplyr::mutate(species_group = "pigs")

  testthat::expect_warning(
    result <- suppressWarnings(
      whep::build_gridded_livestock_emissions(
        grid,
        method_diet = "uniform_medium",
        options = list(tier2_uncovered = "leave_na"),
        data = list(cell_climate = .climate_fixture())
      ),
      classes = "whep_tier2_uncovered"
    ),
    "Unresolved emissions"
  )

  testthat::expect_true(all(is.na(result$enteric_ch4_kt)))
  # NA, never a zero that would look like a real measurement of no emission.
  testthat::expect_false(any(result$enteric_ch4_kt %in% 0))
})

testthat::test_that("a mixed herd keeps the species Tier 2 does resolve", {
  grid <- dplyr::bind_rows(
    .grid_fixture(),
    tibble::tibble(
      lon = 34.25,
      lat = -0.25,
      year = 1961L,
      polity_code = "SLE-1961-2025",
      species_group = "pigs",
      heads = 10000
    )
  )

  result <- suppressMessages(whep::build_gridded_livestock_emissions(
    grid,
    method_diet = "uniform_medium",
    data = list(cell_climate = .climate_fixture())
  ))

  cattle <- dplyr::filter(result, species != "Pigs")
  pigs <- dplyr::filter(result, species == "Pigs")
  testthat::expect_false(anyNA(cattle$enteric_ch4_kt))
  testthat::expect_true(all(cattle$method_enteric == "IPCC_2019_Tier2"))
  testthat::expect_gt(nrow(pigs), 0L)
  testthat::expect_false(anyNA(pigs$enteric_ch4_kt))
  testthat::expect_true(all(
    startsWith(pigs$method_enteric, "IPCC_2019_Tier1;")
  ))
})

# Milk yield (whep#1439) ----------------------------------------------------

.dairy_enteric <- function(grid, ...) {
  whep::build_gridded_livestock_emissions(
    grid,
    method_diet = "uniform_medium",
    data = list(cell_climate = .climate_fixture(), ...)
  ) |>
    dplyr::filter(species == "Cattle, dairy")
}

testthat::test_that("a dairy row with no milk yield aborts, never zero", {
  grid <- dplyr::select(.grid_fixture(), -milk_yield_kg_day)
  testthat::expect_error(
    .dairy_enteric(grid, species_heads = .species_heads_fixture()),
    "no milk yield"
  )
})

testthat::test_that("a dairy row the t_head table misses aborts", {
  grid <- dplyr::select(.grid_fixture(), -milk_yield_kg_day)
  heads <- dplyr::mutate(.milk_heads_fixture(), polity_code = "ROW-1850-2025")
  testthat::expect_error(
    .dairy_enteric(grid, species_heads = heads),
    "no milk yield"
  )
})

testthat::test_that("national t_head milk equals the supplied yield", {
  grid <- .grid_fixture()
  supplied <- .dairy_enteric(grid)
  derived <- .dairy_enteric(
    dplyr::select(grid, -milk_yield_kg_day),
    species_heads = .milk_heads_fixture()
  )
  testthat::expect_equal(
    derived$enteric_ch4_kt,
    supplied$enteric_ch4_kt,
    tolerance = 1e-9
  )
})

testthat::test_that("milk raises dairy enteric CH4 over a zero yield", {
  grid <- .grid_fixture()
  with_milk <- .dairy_enteric(grid)
  no_milk <- .dairy_enteric(dplyr::mutate(grid, milk_yield_kg_day = 0))
  testthat::expect_true(all(with_milk$enteric_ch4_kt > no_milk$enteric_ch4_kt))
})

testthat::test_that("the national grain carries the milk yield too", {
  result <- .dairy_enteric(.grid_fixture())
  zero <- .dairy_enteric(
    dplyr::mutate(.grid_fixture(), milk_yield_kg_day = 0)
  )
  testthat::expect_true(
    all(result$enteric_ch4_national_kt > zero$enteric_ch4_national_kt)
  )
})

testthat::test_that("build_gridded_livestock_emissions runs natively on pure polity_code", {
  # 1. Per-cell feed diet ladder + national grain + milk yield from species_heads
  grid_pol <- dplyr::select(.grid_fixture(), -"milk_yield_kg_day")
  out_pol <- whep::build_gridded_livestock_emissions(
    grid_pol,
    method_diet = "per_cell_feed",
    data = list(
      cell_climate = .climate_fixture(),
      feed_intake = .intake_fixture(),
      species_heads = .milk_heads_fixture()
    )
  ) |>
    dplyr::arrange(.data$lon, .data$lat, .data$species)

  testthat::expect_true("polity_code" %in% names(out_pol))
  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_true(all(out_pol$polity_code == "SLE-1961-2025"))
  testthat::expect_identical(
    out_pol$polity_code,
    out_pol$reporting_polity_code
  )
  testthat::expect_true(all(out_pol$enteric_ch4_kt > 0))
  testthat::expect_true(all(out_pol$manure_ch4_kt > 0))
  testthat::expect_true(all(out_pol$manure_n2o_kt > 0))

  # 2. Aggregate species group split on pure polity_code inputs
  split_pol <- whep::build_gridded_livestock_emissions(
    .sheep_goat_grid(),
    method_diet = "uniform_medium",
    data = list(
      cell_climate = .climate_fixture(),
      species_heads = .species_heads_fixture()
    )
  ) |>
    dplyr::arrange(.data$lon, .data$lat, .data$species)

  testthat::expect_true("polity_code" %in% names(split_pol))
  testthat::expect_false("area_code" %in% names(split_pol))
  testthat::expect_setequal(split_pol$species, c("Sheep", "Goats"))
  testthat::expect_equal(sum(split_pol$heads), sum(.sheep_goat_grid()$heads))
})

# whep#1034: moved unit vocabulary on species_heads --------------------------

testthat::test_that("aggregate species split refuses a moved heads unit label", {
  # species_heads arrives with unit == "head" instead of "heads". Unguarded,
  # the unit filter empties the head table, every aggregate group becomes
  # unsplit_no_national_mix with NA emissions, and head counts still conserve
  # exactly while the warning blames missing species instead of the unit.
  bad_heads <- dplyr::mutate(
    .species_heads_fixture(),
    unit = dplyr::if_else(.data$unit == "heads", "head", .data$unit)
  )
  unguarded <- suppressWarnings(
    testthat::with_mocked_bindings(
      .run_split(.sheep_goat_grid(), heads = bad_heads),
      check_labels_supplied = function(data, ...) invisible(data)
    )
  )
  expect_supplied_guard(
    identity = isTRUE(all.equal(
      sum(unguarded$heads),
      sum(.sheep_goat_grid()$heads)
    )) &&
      all(unguarded$method_species == "unsplit_no_national_mix") &&
      all(is.na(unguarded$enteric_ch4_kt)),
    guard = .run_split(.sheep_goat_grid(), heads = bad_heads),
    class = "whep_absent_label"
  )
  cnd <- testthat::expect_error(
    .run_split(.sheep_goat_grid(), heads = bad_heads),
    class = "whep_absent_label"
  )
  testthat::expect_identical(cnd$absent, "heads")
  testthat::expect_true("head" %in% cnd$observed)
})

testthat::test_that("gridded emissions handle duplicate keys and fallback", {
  # Cell 1 has per-cell feed; cell 2 falls back to national_feed.
  # Duplicate cell-species rows must sum to the same total as a pre-summed row.
  grid_dup <- tibble::tribble(
    ~lon,  ~lat, ~year, ~polity_code,    ~species_group,
    ~heads, ~milk_yield_kg_day,
    34.25, -0.25, 1961L, "SLE-1961-2025", "cattle_dairy",
    60000,                  5,
    34.25, -0.25, 1961L, "SLE-1961-2025", "cattle_dairy",
    60000,                  5,
    34.75,  0.25, 1961L, "SLE-1961-2025", "cattle_dairy",
    80000,                  5,
    34.25, -0.25, 1961L, "SLE-1961-2025", "cattle_non_dairy",
    50000,           NA_real_
  )
  partial_intake <- tibble::tribble(
    ~year, ~polity_code,    ~sub_territory, ~live_anim_code, ~item_cbs_code,
    ~intake_dry_matter,
    1961L, "SLE-1961-2025", "34.25_-0.25",  960L,            2591L,
    9000,
    1961L, "SLE-1961-2025", "34.25_-0.25",  961L,            2105L,
    4000
  )

  res_t2 <- whep::build_gridded_livestock_emissions(
    grid_dup,
    method_diet = "per_cell_feed",
    tier = 2,
    options = list(mms_region = "resolve"),
    data = list(cell_climate = .climate_fixture(), feed_intake = partial_intake)
  )
  testthat::expect_true(tibble::is_tibble(res_t2))
  testthat::expect_null(attr(res_t2, ".internal.selfref"))
  testthat::expect_identical(nrow(res_t2), 3L)
  testthat::expect_setequal(
    res_t2$method_diet,
    c("per_cell_feed", "national_feed")
  )

  ref_t2 <- whep::build_gridded_livestock_emissions(
    .grid_fixture(),
    method_diet = "per_cell_feed",
    tier = 2,
    options = list(mms_region = "resolve"),
    data = list(cell_climate = .climate_fixture(), feed_intake = partial_intake)
  )
  # Duplicate rows (60k + 60k) sum heads and emissions to match a single 120k row.
  testthat::expect_equal(
    sum(res_t2$heads),
    sum(ref_t2$heads),
    tolerance = 1e-12
  )
  for (col in c("enteric_ch4_kt", "manure_ch4_kt", "manure_n2o_kt")) {
    testthat::expect_equal(
      sum(res_t2[[col]]),
      sum(ref_t2[[col]]),
      tolerance = 1e-12
    )
  }

  # Tier 1 duplicate cell-species key path also sums identically.
  res_t1 <- whep::build_gridded_livestock_emissions(
    grid_dup,
    method_diet = "uniform_medium",
    tier = 1,
    data = list(cell_climate = .climate_fixture())
  )
  ref_t1 <- whep::build_gridded_livestock_emissions(
    .grid_fixture(),
    method_diet = "uniform_medium",
    tier = 1,
    data = list(cell_climate = .climate_fixture())
  )
  testthat::expect_identical(nrow(res_t1), 3L)
  for (col in c("enteric_ch4_kt", "manure_ch4_kt", "manure_n2o_kt")) {
    testthat::expect_equal(
      sum(res_t1[[col]]),
      sum(ref_t1[[col]]),
      tolerance = 1e-12
    )
  }
})

# Conservation, homogeneity, determinism, and edge cases ----------------------

testthat::test_that("Tier 1 and uniform-climate Tier 2 conserve gridded == national totals exactly", {
  # Tier 1 across differing cell climate zones: divergence is identically 1
  t1 <- whep::build_gridded_livestock_emissions(
    .grid_fixture(),
    method_diet = "uniform_medium",
    tier = 1,
    data = list(cell_climate = .climate_fixture())
  )
  for (col in c("enteric_ch4", "manure_ch4", "manure_n2o")) {
    div_col <- paste0("divergence_", col)
    kt_col <- paste0(col, "_kt")
    nat_col <- paste0(col, "_national_kt")
    testthat::expect_true(all(t1[[kt_col]] >= 0))
    testthat::expect_equal(
      t1[[div_col]],
      rep(1, nrow(t1)),
      tolerance = 1e-12
    )
    testthat::expect_equal(t1[[kt_col]], t1[[nat_col]], tolerance = 1e-12)
  }

  # Tier 2 when all cells share identical temperature and diet: divergence == 1
  unif_clim <- dplyr::mutate(
    .climate_fixture(),
    mean_annual_temp_c = 21.1,
    climate_zone = "Warm"
  )
  t2_unif <- whep::build_gridded_livestock_emissions(
    .grid_fixture(),
    method_diet = "uniform_medium",
    tier = 2,
    data = list(cell_climate = unif_clim)
  )
  for (col in c("enteric_ch4", "manure_ch4", "manure_n2o")) {
    div_col <- paste0("divergence_", col)
    kt_col <- paste0(col, "_kt")
    nat_col <- paste0(col, "_national_kt")
    testthat::expect_equal(
      t2_unif[[div_col]],
      rep(1, nrow(t2_unif)),
      tolerance = 1e-12
    )
    testthat::expect_equal(
      t2_unif[[kt_col]],
      t2_unif[[nat_col]],
      tolerance = 1e-12
    )
  }
})

testthat::test_that("gridded emissions satisfy head homogeneity, national rescaling conservation, and polity-year independence", {
  # Rescaled national columns conserve national-grain totals even when cells diverge
  base_res <- whep::build_gridded_livestock_emissions(
    .grid_fixture(),
    method_diet = "per_cell_feed",
    tier = 2,
    data = list(
      cell_climate = .climate_fixture(),
      feed_intake = .intake_fixture()
    )
  )
  # Independent national-grain check on head-weighted mean temperature (19.62 C)
  dairy_nat_grid <- tibble::tibble(
    lon = 34.25,
    lat = -0.25,
    year = 1961L,
    polity_code = "SLE-1961-2025",
    species_group = "cattle_dairy",
    heads = 200000,
    milk_yield_kg_day = 5
  )
  dairy_nat_clim <- tibble::tibble(
    lon = 34.25,
    lat = -0.25,
    year = 1961L,
    mean_annual_temp_c = (120000 * 21.1 + 80000 * 17.4) / 200000,
    climate_zone = "Warm",
    method_climate_zone = "national_head_weighted_mean"
  )
  nat_ref <- whep::build_gridded_livestock_emissions(
    dairy_nat_grid,
    method_diet = "national_feed",
    tier = 2,
    data = list(
      cell_climate = dairy_nat_clim,
      feed_intake = dplyr::select(.intake_fixture(), -"sub_territory")
    )
  )
  dairy_rows <- dplyr::filter(base_res, .data$species == "Cattle, dairy")
  for (col in c("enteric_ch4", "manure_ch4", "manure_n2o")) {
    nat_c <- paste0(col, "_national_kt")
    kt_c <- paste0(col, "_kt")
    div_c <- paste0("divergence_", col)
    testthat::expect_equal(
      sum(dairy_rows[[nat_c]]),
      nat_ref[[kt_c]],
      tolerance = 1e-12
    )
    testthat::expect_equal(
      sum(dairy_rows[[kt_c]]) / nat_ref[[kt_c]],
      dairy_rows[[div_c]][[1L]],
      tolerance = 1e-12
    )
  }
  # Exact positive homogeneity: scaling heads by k scales all kt columns by k
  # while leaving divergence ratios invariant
  k <- 3.5
  scaled_grid <- dplyr::mutate(.grid_fixture(), heads = .data$heads * k)
  scaled_res <- whep::build_gridded_livestock_emissions(
    scaled_grid,
    method_diet = "per_cell_feed",
    tier = 2,
    data = list(
      cell_climate = .climate_fixture(),
      feed_intake = .intake_fixture()
    )
  )
  ord_cols <- c("year", "polity_code", "lon", "lat", "species")
  b_ord <- dplyr::arrange(base_res, dplyr::across(dplyr::all_of(ord_cols)))
  s_ord <- dplyr::arrange(scaled_res, dplyr::across(dplyr::all_of(ord_cols)))
  for (col in c("enteric_ch4", "manure_ch4", "manure_n2o")) {
    kt_c <- paste0(col, "_kt")
    nat_c <- paste0(col, "_national_kt")
    div_c <- paste0("divergence_", col)
    testthat::expect_equal(s_ord[[kt_c]], b_ord[[kt_c]] * k, tolerance = 1e-11)
    testthat::expect_equal(
      s_ord[[nat_c]],
      b_ord[[nat_c]] * k,
      tolerance = 1e-11
    )
    testthat::expect_equal(s_ord[[div_c]], b_ord[[div_c]], tolerance = 1e-12)
  }

  # Determinism and row-order invariance
  rev_res <- whep::build_gridded_livestock_emissions(
    .grid_fixture()[rev(seq_len(nrow(.grid_fixture()))), ],
    method_diet = "per_cell_feed",
    tier = 2,
    data = list(
      cell_climate = .climate_fixture(),
      feed_intake = .intake_fixture()
    )
  )
  r_ord <- dplyr::arrange(rev_res, dplyr::across(dplyr::all_of(ord_cols)))
  testthat::expect_equal(r_ord, b_ord, tolerance = 1e-12)

  # Multi-polity, multi-year independence (no cross-polity or cross-year leakage)
  g1 <- .grid_fixture()
  g2 <- dplyr::mutate(
    .grid_fixture(),
    polity_code = "KEN-1926-1963",
    year = 1962L
  )
  c2 <- dplyr::mutate(.climate_fixture(), year = 1962L)
  clim_both <- dplyr::bind_rows(.climate_fixture(), c2)

  solo_1 <- whep::build_gridded_livestock_emissions(
    g1,
    method_diet = "uniform_medium",
    data = list(cell_climate = .climate_fixture())
  )
  solo_2 <- whep::build_gridded_livestock_emissions(
    g2,
    method_diet = "uniform_medium",
    data = list(cell_climate = c2)
  )
  joint <- whep::build_gridded_livestock_emissions(
    dplyr::bind_rows(g1, g2),
    method_diet = "uniform_medium",
    data = list(cell_climate = clim_both)
  )
  testthat::expect_equal(
    dplyr::arrange(joint, dplyr::across(dplyr::all_of(ord_cols))),
    dplyr::arrange(
      dplyr::bind_rows(solo_1, solo_2),
      dplyr::across(dplyr::all_of(ord_cols))
    ),
    tolerance = 1e-12
  )
})

testthat::test_that("0-row, all-zero-head, all-dropped-climate, and single-cell inputs work cleanly", {
  empty_grid <- .grid_fixture()[0L, ]
  nat_intake <- dplyr::select(.intake_fixture(), -"sub_territory")

  for (tr in c(1, 2)) {
    for (md in c("uniform_medium", "national_feed", "per_cell_feed")) {
      fi <- if (md == "national_feed") nat_intake else .intake_fixture()
      r0 <- whep::build_gridded_livestock_emissions(
        empty_grid,
        method_diet = md,
        tier = tr,
        data = list(cell_climate = .climate_fixture(), feed_intake = fi)
      )
      testthat::expect_s3_class(r0, "tbl_df")
      testthat::expect_equal(nrow(r0), 0L)
      testthat::expect_null(attr(r0, ".internal.selfref"))
    }
  }

  # All-zero and NA heads return 0-row tibble
  zero_grid <- dplyr::mutate(.grid_fixture(), heads = c(0, NA_real_, 0))
  r_zero <- whep::build_gridded_livestock_emissions(
    zero_grid,
    method_diet = "uniform_medium",
    data = list(cell_climate = .climate_fixture())
  )
  testthat::expect_equal(nrow(r_zero), 0L)

  # All cells dropped by method_climate_gap = "drop" warn and return 0-row tibble
  wrong_yr_clim <- dplyr::mutate(.climate_fixture(), year = 1962L)
  for (tr in c(1, 2)) {
    testthat::expect_warning(
      r_drop <- whep::build_gridded_livestock_emissions(
        .grid_fixture(),
        method_diet = "uniform_medium",
        method_climate_gap = "drop",
        tier = tr,
        data = list(cell_climate = wrong_yr_clim)
      ),
      "250000"
    )
    testthat::expect_equal(nrow(r_drop), 0L)
  }

  # Single-cell, single-polity, single-year build has exact divergence == 1
  one_cell <- .grid_fixture()[1L, ]
  r_one <- whep::build_gridded_livestock_emissions(
    one_cell,
    method_diet = "uniform_medium",
    data = list(cell_climate = .climate_fixture())
  )
  testthat::expect_equal(nrow(r_one), 1L)
  testthat::expect_equal(r_one$divergence_enteric_ch4, 1, tolerance = 1e-12)
  testthat::expect_equal(r_one$divergence_manure_ch4, 1, tolerance = 1e-12)
  testthat::expect_equal(r_one$divergence_manure_n2o, 1, tolerance = 1e-12)
})

testthat::test_that("supplied diet rung, national_feed, heads column, and edge feed_intake work", {
  # Partial caller-supplied diet_quality: supplied rows keep method_diet = "supplied"
  grid_diet <- dplyr::mutate(
    .grid_fixture(),
    diet_quality = c("High", NA_character_, "Low")
  )
  res_sup <- whep::build_gridded_livestock_emissions(
    grid_diet,
    method_diet = "uniform_medium",
    data = list(cell_climate = .climate_fixture())
  ) |>
    dplyr::arrange(.data$lon, .data$species)
  testthat::expect_identical(
    res_sup$method_diet,
    c("supplied", "supplied", "uniform_medium")
  )
  testthat::expect_identical(res_sup$diet_quality, c("High", "Low", "Medium"))

  # method_diet = "national_feed" accepts CBS-grain feed_intake (no sub_territory)
  # and ignores zero, negative, NA, NaN, and Inf dry-matter rows beside valid feed
  nat_fi <- tibble::tribble(
    ~year, ~polity_code,    ~live_anim_code, ~item_cbs_code, ~intake_dry_matter,
    1961L, "SLE-1961-2025", 960L,            2555L,          9000,
    1961L, "SLE-1961-2025", 960L,            2106L,          0,
    1961L, "SLE-1961-2025", 960L,            2106L,          -50,
    1961L, "SLE-1961-2025", 960L,            2106L,          NA_real_,
    1961L, "SLE-1961-2025", 960L,            2106L,          NaN,
    1961L, "SLE-1961-2025", 961L,            2106L,          4000
  )
  res_nf <- whep::build_gridded_livestock_emissions(
    .grid_fixture(),
    method_diet = "national_feed",
    data = list(cell_climate = .climate_fixture(), feed_intake = nat_fi)
  )
  testthat::expect_true(all(res_nf$method_diet == "national_feed"))
  testthat::expect_equal(
    unique(res_nf$diet_quality[res_nf$species == "Cattle, dairy"]),
    "High"
  )
  testthat::expect_equal(
    unique(res_nf$diet_quality[res_nf$species == "Cattle, non-dairy"]),
    "Low"
  )

  # species_heads using `heads` column without a `unit` column splits cleanly
  heads_alt <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~heads,
    1961L, "SLE-1961-2025", 976L,           300,
    1961L, "SLE-1961-2025", 1016L,          100
  )
  res_alt <- whep::build_gridded_livestock_emissions(
    .sheep_goat_grid(),
    method_diet = "uniform_medium",
    data = list(cell_climate = .climate_fixture(), species_heads = heads_alt)
  )
  testthat::expect_setequal(res_alt$species, c("Sheep", "Goats"))
  testthat::expect_equal(sum(res_alt$heads), sum(.sheep_goat_grid()$heads))

  # livestock_emissions_to_kt: 0-row, NA preservation, restricted provenance, bad tier
  kt_0 <- whep::livestock_emissions_to_kt(
    tibble::tibble(
      enteric_ch4_tier2 = numeric(),
      manure_ch4_tier2 = numeric(),
      manure_n2o_total = numeric()
    ),
    tier = 2
  )
  testthat::expect_equal(nrow(kt_0), 0L)
  testthat::expect_true(all(
    c("enteric_ch4_kt", "manure_ch4_kt", "manure_n2o_kt") %in% names(kt_0)
  ))

  kt_na <- whep::livestock_emissions_to_kt(
    tibble::tibble(
      enteric_ch4_tier1 = c(1e6, NA_real_),
      manure_ch4_tier1 = c(NA_real_, 2e6),
      manure_n2o_total = c(0, 5e5)
    ),
    tier = 1
  )
  testthat::expect_equal(kt_na$enteric_ch4_kt, c(1, NA_real_))
  testthat::expect_equal(kt_na$manure_ch4_kt, c(NA_real_, 2))
  testthat::expect_equal(kt_na$manure_n2o_kt, c(0, 0.5))

  kt_res <- whep::whep_carry_access(tibble::tibble(
    enteric_ch4_tier1 = 1e6,
    manure_ch4_tier1 = 1e6,
    manure_n2o_total = 1e6,
    data_access = "restricted"
  )) |>
    dplyr::select(-"data_access") |>
    whep::livestock_emissions_to_kt(tier = 1)
  testthat::expect_identical(whep::whep_data_access(kt_res), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(kt_res),
    class = "whep_restricted_publish"
  )
  testthat::expect_error(whep::livestock_emissions_to_kt(kt_na, tier = 3))
})

testthat::test_that("data.table parity, validation aborts, and mocked external readers work offline", {
  # data.table inputs match tibble output without selfref or caller mutation
  g_dt <- data.table::as.data.table(.grid_fixture())
  c_dt <- data.table::as.data.table(.climate_fixture())
  f_dt <- data.table::as.data.table(.intake_fixture())
  g_snap <- data.table::copy(g_dt)
  c_snap <- data.table::copy(c_dt)
  f_snap <- data.table::copy(f_dt)

  res_tbl <- whep::build_gridded_livestock_emissions(
    .grid_fixture(),
    method_diet = "per_cell_feed",
    data = list(
      cell_climate = .climate_fixture(),
      feed_intake = .intake_fixture()
    )
  )
  res_dt <- whep::build_gridded_livestock_emissions(
    g_dt,
    method_diet = "per_cell_feed",
    data = list(cell_climate = c_dt, feed_intake = f_dt)
  )
  testthat::expect_identical(res_dt, res_tbl)
  testthat::expect_s3_class(res_dt, "tbl_df")
  testthat::expect_null(attr(res_dt, ".internal.selfref"))
  testthat::expect_identical(g_dt, g_snap)
  testthat::expect_identical(c_dt, c_snap)
  testthat::expect_identical(f_dt, f_snap)

  # Validation abort branches
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(NULL),
    "required"
  )
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(
      dplyr::select(.grid_fixture(), -"species_group"),
      method_diet = "uniform_medium",
      data = list(cell_climate = .climate_fixture())
    ),
    "species"
  )
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(
      .grid_fixture(),
      method_diet = "uniform_medium",
      tier = 3,
      data = list(cell_climate = .climate_fixture())
    )
  )
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(
      .grid_fixture(),
      method_diet = "uniform_medium",
      method_species = "bogus",
      data = list(cell_climate = .climate_fixture())
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(
      .grid_fixture(),
      method_diet = "per_cell_feed",
      data = list(
        cell_climate = .climate_fixture(),
        feed_intake = dplyr::select(.intake_fixture(), -"sub_territory")
      )
    ),
    "sub_territory"
  )
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(
      tibble::tibble(
        lon = 34.25,
        lat = -0.25,
        year = 1961L,
        polity_code = "SLE-1961-2025",
        species = "Unicorn",
        heads = 100
      ),
      method_diet = "per_cell_feed",
      data = list(
        cell_climate = .climate_fixture(),
        feed_intake = .intake_fixture()
      )
    ),
    "item_cbs_code"
  )

  # Mocked external readers when data$cell_climate and data$species_heads are NULL
  calls <- new.env(parent = emptyenv())
  calls$clim_n <- 0L
  calls$heads_n <- 0L
  testthat::local_mocked_bindings(
    build_cell_climate_zone = function(years, ...) {
      calls$clim_n <- calls$clim_n + 1L
      calls$clim_years <- years
      .climate_fixture()
    },
    .read_species_heads = function(years) {
      calls$heads_n <- calls$heads_n + 1L
      calls$heads_years <- years
      .species_heads_fixture()
    },
    .package = "whep"
  )

  res_mock <- whep::build_gridded_livestock_emissions(
    .sheep_goat_grid(),
    method_diet = "uniform_medium",
    data = list()
  )
  res_exp <- whep::build_gridded_livestock_emissions(
    .sheep_goat_grid(),
    method_diet = "uniform_medium",
    data = list(
      cell_climate = .climate_fixture(),
      species_heads = .species_heads_fixture()
    )
  )
  testthat::expect_identical(calls$clim_n, 1L)
  testthat::expect_identical(calls$heads_n, 1L)
  testthat::expect_identical(calls$clim_years, 1961L)
  testthat::expect_identical(calls$heads_years, 1961L)
  testthat::expect_equal(res_mock, res_exp, tolerance = 1e-12)

  # Dairy herd without milk_yield_kg_day also calls mocked .read_species_heads
  milk_calls <- new.env(parent = emptyenv())
  milk_calls$n <- 0L
  testthat::local_mocked_bindings(
    .read_species_heads = function(years) {
      milk_calls$n <- milk_calls$n + 1L
      .milk_heads_fixture()
    },
    .package = "whep"
  )
  res_milk_mock <- whep::build_gridded_livestock_emissions(
    dplyr::select(.grid_fixture(), -"milk_yield_kg_day"),
    method_diet = "uniform_medium",
    data = list(cell_climate = .climate_fixture())
  )
  testthat::expect_identical(milk_calls$n, 1L)
  testthat::expect_true(all(res_milk_mock$enteric_ch4_kt > 0))
})

testthat::test_that("build_gridded_livestock_emissions propagates restricted provenance from all inputs (BUG-LVE-1)", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  herd <- .grid_fixture()
  clim <- .climate_fixture()
  intake <- .intake_fixture()

  cases <- list(
    whep::build_gridded_livestock_emissions(
      mark_res(herd),
      method_diet = "uniform_medium",
      data = list(cell_climate = clim)
    ),
    whep::build_gridded_livestock_emissions(
      herd,
      method_diet = "uniform_medium",
      data = list(cell_climate = mark_res(clim))
    ),
    whep::build_gridded_livestock_emissions(
      herd,
      method_diet = "per_cell_feed",
      data = list(cell_climate = clim, feed_intake = mark_res(intake))
    ),
    whep::build_gridded_livestock_emissions(
      .sheep_goat_grid(),
      method_diet = "uniform_medium",
      data = list(
        cell_climate = clim,
        species_heads = mark_res(.species_heads_fixture())
      )
    ),
    whep::build_gridded_livestock_emissions(
      mark_res(herd)[0L, ],
      method_diet = "uniform_medium",
      data = list(cell_climate = clim)
    )
  )

  for (res in cases) {
    testthat::expect_identical(whep::whep_data_access(res), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(res),
      class = "whep_restricted_publish"
    )
  }

  # Restricted provenance from mocked internal readers also propagates
  testthat::local_mocked_bindings(
    build_cell_climate_zone = function(years, ...) mark_res(clim),
    .read_species_heads = function(years) mark_res(.species_heads_fixture()),
    .package = "whep"
  )
  res_int <- whep::build_gridded_livestock_emissions(
    .sheep_goat_grid(),
    method_diet = "uniform_medium",
    data = list()
  )
  testthat::expect_identical(whep::whep_data_access(res_int), "restricted")
})

testthat::test_that("duplicate cell-species herd rows conserve heads and emit 1 row per cell-species (BUG-LVE-2)", {
  clim <- .climate_fixture()[1L, ]
  herd_ref <- tibble::tibble(
    lon = 34.25,
    lat = -0.25,
    year = 1961L,
    polity_code = "SLE-1961-2025",
    species_group = "cattle_dairy",
    heads = 120000,
    milk_yield_kg_day = 5
  )
  herd_eq <- tibble::tibble(
    lon = c(34.25, 34.25),
    lat = c(-0.25, -0.25),
    year = 1961L,
    polity_code = "SLE-1961-2025",
    species_group = "cattle_dairy",
    heads = c(60000, 60000),
    milk_yield_kg_day = 5
  )
  herd_uneq <- dplyr::mutate(herd_eq, heads = c(40000, 80000))

  for (tr in c(1, 2)) {
    ref <- whep::build_gridded_livestock_emissions(
      herd_ref,
      method_diet = "uniform_medium",
      tier = tr,
      data = list(cell_climate = clim)
    )
    for (h_dup in list(herd_eq, herd_uneq)) {
      got <- whep::build_gridded_livestock_emissions(
        h_dup,
        method_diet = "uniform_medium",
        tier = tr,
        data = list(cell_climate = clim)
      )
      testthat::expect_identical(nrow(got), 1L)
      testthat::expect_equal(got$heads, 120000, tolerance = 1e-12)
      testthat::expect_equal(
        got$enteric_ch4_kt,
        ref$enteric_ch4_kt,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        got$manure_ch4_kt,
        ref$manure_ch4_kt,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        got$manure_n2o_kt,
        ref$manure_n2o_kt,
        tolerance = 1e-12
      )
      testthat::expect_identical(names(got), names(ref))
    }
  }
})

testthat::test_that("duplicate (lon, lat, year) rows in cell_climate abort instead of doubling emissions (BUG-LVE-3)", {
  clim_dup <- dplyr::bind_rows(.climate_fixture(), .climate_fixture()[1L, ])
  testthat::expect_error(
    whep::build_gridded_livestock_emissions(
      .grid_fixture()[1L, ],
      method_diet = "uniform_medium",
      data = list(cell_climate = clim_dup)
    ),
    class = "whep_cell_climate_duplicate"
  )
})

testthat::test_that("non-finite and negative heads abort cleanly without climate warnings (BUG-LVE-4)", {
  base_herd <- .grid_fixture()[1L, ]
  for (bad_h in c(Inf, -Inf, NaN, -50000)) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::build_gridded_livestock_emissions(
          dplyr::mutate(base_herd, heads = bad_h),
          method_diet = "uniform_medium",
          data = list(cell_climate = .climate_fixture())
        ),
        class = "whep_gridded_livestock_heads"
      )
    )
  }
})

testthat::test_that("zero-emission species return 0 for national_kt while keeping 0/0 divergence NA (BUG-LVE-5)", {
  chk <- tibble::tibble(
    lon = 34.25,
    lat = -0.25,
    year = 1961L,
    polity_code = "SLE-1961-2025",
    species_group = "chickens_layers",
    heads = 500000
  )
  out <- whep::build_gridded_livestock_emissions(
    chk,
    method_diet = "uniform_medium",
    tier = 1,
    data = list(cell_climate = .climate_fixture()[1L, ])
  )
  testthat::expect_equal(out$enteric_ch4_kt, 0)
  testthat::expect_equal(out$enteric_ch4_national_kt, 0)
  testthat::expect_true(is.na(out$divergence_enteric_ch4))
  testthat::expect_gt(out$manure_ch4_national_kt, 0)
  testthat::expect_gt(out$manure_n2o_national_kt, 0)

  # Unresolved NA emissions under leave_na stay NA (never turned into 0)
  pigs <- dplyr::mutate(chk, species_group = "pigs")
  out_na <- suppressWarnings(
    whep::build_gridded_livestock_emissions(
      pigs,
      method_diet = "uniform_medium",
      tier = 2,
      options = list(tier2_uncovered = "leave_na"),
      data = list(cell_climate = .climate_fixture()[1L, ])
    )
  )
  testthat::expect_true(is.na(out_na$enteric_ch4_kt))
  testthat::expect_true(is.na(out_na$enteric_ch4_national_kt))
})

testthat::test_that("livestock_emissions_to_kt returns clean tbl_df on data.table without mutating caller (BUG-LVE-6)", {
  dt <- data.table::data.table(
    enteric_ch4_tier1 = 2e6,
    manure_ch4_tier1 = 1e6,
    manure_n2o_total = 5e5
  )
  dt_snap <- data.table::copy(dt)
  out <- whep::livestock_emissions_to_kt(dt, tier = 1)

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_false(inherits(out, "data.table"))
  testthat::expect_null(attr(out, ".internal.selfref"))
  testthat::expect_equal(out$enteric_ch4_kt, 2)
  testthat::expect_equal(out$manure_ch4_kt, 1)
  testthat::expect_equal(out$manure_n2o_kt, 0.5)
  testthat::expect_identical(dt, dt_snap)
  testthat::expect_false("enteric_ch4_kt" %in% names(dt))

  # Restricted data.table also becomes a restricted tbl_df
  dt_res <- whep::whep_carry_access(data.table::data.table(
    enteric_ch4_tier2 = 2e6,
    manure_ch4_tier2 = 1e6,
    manure_n2o_total = 5e5,
    data_access = "restricted"
  ))
  data.table::set(dt_res, j = "data_access", value = NULL)
  out_res <- whep::livestock_emissions_to_kt(dt_res, tier = 2)
  testthat::expect_s3_class(out_res, "tbl_df")
  testthat::expect_false(inherits(out_res, "data.table"))
  testthat::expect_null(attr(out_res, ".internal.selfref"))
  testthat::expect_identical(whep::whep_data_access(out_res), "restricted")

  # 0-row data.table also returns clean 0-row tbl_df
  out_0 <- whep::livestock_emissions_to_kt(dt[0L], tier = 1)
  testthat::expect_s3_class(out_0, "tbl_df")
  testthat::expect_false(inherits(out_0, "data.table"))
  testthat::expect_null(attr(out_0, ".internal.selfref"))
  testthat::expect_identical(nrow(out_0), 0L)
})
