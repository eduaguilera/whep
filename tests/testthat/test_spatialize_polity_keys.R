.polity_crop_fixture <- function() {
  list(
    country_areas = tibble::tribble(
      ~year, ~polity_code, ~item_prod_code, ~harvested_area_ha,
      1900L, "AAA-1800-1950", 15L, 30,
      1900L, "BBB-1800-1950", 15L, 70
    ),
    crop_patterns = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 0.25, 15L, 1,
      0.75, 0.25, 15L, 1
    ),
    gridded_cropland = tibble::tribble(
      ~lon, ~lat, ~year, ~cropland_ha,
      0.25, 0.25, 1900L, 100,
      0.75, 0.25, 1900L, 100
    ),
    country_grid = tibble::tribble(
      ~lon, ~lat, ~polity_code, ~cell_area_frac, ~start_year, ~end_year,
      0.25, 0.25, "AAA-1800-1950", 1, 1800L, 1950L,
      0.75, 0.25, "BBB-1800-1950", 1, 1800L, 1950L
    )
  )
}

.polity_capacity_fixture <- function() {
  fix <- .polity_crop_fixture()
  fix$country_areas$harvested_area_ha <- c(150, 10)
  fix$country_grid <- dplyr::bind_rows(
    fix$country_grid,
    dplyr::mutate(fix$country_grid[1, ], lon = 1.25)
  )
  fix$gridded_cropland <- dplyr::bind_rows(
    fix$gridded_cropland,
    tibble::tibble(lon = 1.25, lat = 0.25, year = 1900L, cropland_ha = 100)
  )
  fix$crop_patterns <- dplyr::bind_rows(
    fix$crop_patterns,
    tibble::tibble(
      lon = 1.25,
      lat = 0.25,
      item_prod_code = 15L,
      harvest_fraction = 0.1
    )
  )
  fix
}

.run_polity_crop <- function(fixture, config = list()) {
  do.call(whep::build_gridded_landuse, c(fixture, list(config = config)))
}

testthat::test_that("native irrigated targets cannot disappear without water", {
  fix <- .polity_crop_fixture()
  fix$country_areas$irrigated_area_ha <- c(10, 0)
  testthat::expect_error(.run_polity_crop(fix))
  fix$gridded_cropland$irrigated_ha <- c(0, 10)
  testthat::expect_error(
    .run_polity_crop(fix),
    class = "whep_polity_input_irrigation"
  )
  fix$gridded_cropland$irrigated_ha <- c(10, 0)
  out <- .run_polity_crop(fix)
  testthat::expect_equal(out$rainfed_ha + out$irrigated_ha, c(30, 70))
  testthat::expect_equal(out$irrigated_ha, c(10, 0))
  fix$country_grid <- dplyr::select(fix$country_grid, -start_year, -end_year)
  testthat::expect_equal(.run_polity_crop(fix), out)
})

testthat::test_that("native targets cannot silently lose an undated territory", {
  purrr::walk(list(NA_integer_, Inf, 1900.5, "1900"), \(invalid) {
    fix <- .polity_crop_fixture()
    fix$country_areas$year[1] <- invalid
    testthat::expect_error(.run_polity_crop(fix), class = "whep_polity_key")
  })
})

testthat::test_that("crop allocation uses polity identity without FAOSTAT", {
  out <- .run_polity_crop(.polity_crop_fixture())
  testthat::expect_setequal(
    out$polity_code,
    c("AAA-1800-1950", "BBB-1800-1950")
  )
  testthat::expect_equal(out$rainfed_ha, c(30, 70))
  testthat::expect_equal(out$lon, c(0.25, 0.75))
  testthat::expect_false("area_code" %in% names(out))
})

testthat::test_that("a shared numeric bucket cannot merge distinct polities", {
  fix <- .polity_crop_fixture()
  fix$country_areas$area_code <- 999L
  fix$country_grid$area_code <- 999L
  testthat::expect_equal(
    .run_polity_crop(fix),
    .run_polity_crop(.polity_crop_fixture())
  )
})

testthat::test_that("native identity refuses unresolved and ambiguous inputs", {
  fix <- .polity_crop_fixture()
  fix$country_areas$polity_code[1] <- NA_character_
  testthat::expect_error(.run_polity_crop(fix), class = "whep_polity_key")
  fix <- .polity_crop_fixture()
  fix$country_areas <- dplyr::bind_rows(
    fix$country_areas,
    fix$country_areas[1, ]
  )
  testthat::expect_error(.run_polity_crop(fix), class = "whep_polity_key")
  fix <- .polity_crop_fixture()
  fix$country_grid$area_code <- 1L
  fix$country_grid$polity_code <- NULL
  testthat::expect_error(.run_polity_crop(fix), class = "whep_polity_key")
})

testthat::test_that("a missing polity or wrong epoch cannot reassign targets", {
  fix <- .polity_crop_fixture()
  fix$country_grid$polity_code[1] <- "SUCCESSOR-1950-2025"
  testthat::expect_error(.run_polity_crop(fix), class = "whep_polity_support")
  fix <- .polity_crop_fixture()
  fix$country_grid$end_year[1] <- 1900L
  testthat::expect_error(.run_polity_crop(fix), class = "whep_polity_support")
})

testthat::test_that("capacity redistribution stays within the polity", {
  fix <- .polity_capacity_fixture()
  testthat::expect_no_warning(out <- .run_polity_crop(fix))
  sums <- dplyr::summarise(out, total = sum(rainfed_ha), .by = polity_code)
  testthat::expect_equal(
    sums$total[match(fix$country_areas$polity_code, sums$polity_code)],
    c(150, 10)
  )
  testthat::expect_equal(out$rainfed_ha[out$polity_code == "BBB-1800-1950"], 10)
  # Feasible redistribution converges within the existing 1e-4 ha tolerance.
  # Keep every target inside its own polity and check cell attribution too.
  testthat::expect_lte(max(out$rainfed_ha), 100 + 1e-4)
  testthat::expect_gt(out$rainfed_ha[out$lon == 1.25], 150 * 0.1 / 1.1)
})


testthat::test_that("infeasible native capacity warns without moving targets", {
  fix <- .polity_capacity_fixture()
  fix$country_areas$harvested_area_ha <- c(250, 10)
  testthat::expect_warning(out <- .run_polity_crop(fix), "capacity")
  sums <- dplyr::summarise(out, total = sum(rainfed_ha), .by = polity_code)
  testthat::expect_equal(
    sums$total[match(fix$country_areas$polity_code, sums$polity_code)],
    c(250, 10)
  )
  testthat::expect_equal(out$rainfed_ha[out$polity_code == "BBB-1800-1950"], 10)
  testthat::expect_gt(max(out$rainfed_ha), 100)
})

testthat::test_that("native CFT aggregation retains independent polity totals", {
  fix <- .polity_crop_fixture()
  out <- .run_polity_crop(
    fix,
    list(
      cft_mapping = tibble::tribble(
    ~item_prod_code, ~cft_name,
    15L, "cereal"
  )
    )
  )
  testthat::expect_setequal(out$polity_code, fix$country_areas$polity_code)
  testthat::expect_equal(out$rainfed_ha, c(30, 70))
  testthat::expect_equal(out$cft_name, rep("cereal", 2))
})

testthat::test_that("native inputs reject duplicate support and bucket folding", {
  fix <- .polity_crop_fixture()
  fix$country_grid <- dplyr::bind_rows(fix$country_grid, fix$country_grid[1, ])
  testthat::expect_error(.run_polity_crop(fix), class = "whep_polity_key")
  testthat::expect_error(
    .run_polity_crop(.polity_crop_fixture(), list(area_key = "polity_area")),
    class = "whep_polity_key"
  )
})

testthat::test_that("type constraints and pattern underflow use polity groups", {
  fix <- .polity_crop_fixture()
  fix$crop_patterns$harvest_fraction <- c(1e-10, 1)
  out <- suppressMessages(.run_polity_crop(
    fix,
    list(
      pattern_signal_floor = 1e-8,
      type_mapping = tibble::tribble(~item_prod_code, ~luh2_type, 15L, "c3ann"),
      type_cropland = tibble::tribble(
      ~lon, ~lat, ~year, ~luh2_type, ~type_ha, ~type_irrig_ha,
      0.25, 0.25, 1900L, "c3ann", 100, 0,
      0.75, 0.25, 1900L, "c3ann", 100, 0
    )
    )
  ))
  testthat::expect_equal(out$rainfed_ha, c(30, 70))
  testthat::expect_equal(out$polity_code, fix$country_areas$polity_code)
})

testthat::test_that("native crop support excludes its terminal end year", {
  fix <- .polity_crop_fixture()
  fix$country_areas$year <- 1950L
  fix$gridded_cropland$year <- 1950L
  testthat::expect_error(
    .run_polity_crop(fix),
    class = "whep_polity_support"
  )
})

testthat::test_that("native static and explicit annual grids preserve exact keys", {
  fix <- .polity_crop_fixture()
  fix$country_grid <- dplyr::select(fix$country_grid, -start_year, -end_year)
  static <- .run_polity_crop(fix)
  fix$country_grid$year <- 1900L
  testthat::expect_equal(.run_polity_crop(fix), static)
  fix$country_grid$year <- 1901L
  testthat::expect_error(.run_polity_crop(fix), class = "whep_polity_support")
})

testthat::test_that("native targets cannot silently discard unknown area", {
  purrr::walk(list(NA_real_, Inf, -1, "30"), \(invalid) {
    fix <- .polity_crop_fixture()
    fix$country_areas$harvested_area_ha[1] <- invalid
    testthat::expect_error(.run_polity_crop(fix), class = "whep_polity_key")
  })
})

testthat::test_that("native temporal metadata cannot silently widen support", {
  fix <- .polity_crop_fixture()
  fix$country_grid$start_year[1] <- NA_integer_
  testthat::expect_error(.run_polity_crop(fix), class = "whep_polity_key")
  fix <- .polity_crop_fixture()
  fix$country_grid$end_year <- NULL
  testthat::expect_error(.run_polity_crop(fix), class = "whep_polity_key")
  fix <- .polity_crop_fixture()
  fix$country_grid$year <- 1900L
  fix$country_grid$end_year <- 1800L
  testthat::expect_error(.run_polity_crop(fix), class = "whep_polity_key")
})

testthat::test_that("native annual dates agree with explicit support intervals", {
  fix <- .polity_crop_fixture()
  expected <- .run_polity_crop(fix)
  fix$country_grid$year <- 1900L
  testthat::expect_equal(.run_polity_crop(fix), expected)
  purrr::walk(list(NA_integer_, Inf, 1900.5, "1900"), \(invalid) {
    bad <- fix
    bad$country_grid$year[1] <- invalid
    testthat::expect_error(.run_polity_crop(bad), class = "whep_polity_key")
  })
  fix$country_grid$end_year <- 1900L
  testthat::expect_error(.run_polity_crop(fix), class = "whep_polity_key")
})

testthat::test_that("native interval aliases cannot select conflicting periods", {
  fix <- .polity_crop_fixture()
  expected <- .run_polity_crop(fix)
  fix$country_grid <- dplyr::rename(
    fix$country_grid,
    valid_from = start_year,
    valid_to = end_year
  )
  testthat::expect_equal(.run_polity_crop(fix), expected)
  fix$country_grid$start_year <- 1800L
  fix$country_grid$end_year <- 1950L
  testthat::expect_error(.run_polity_crop(fix), class = "whep_polity_key")
})

testthat::test_that("prepared water check inspects only requested years (whep#1832)", {
  # Mirrors the Cyprus-1851 failure when requesting 2010: a polity has a
  # positive irrigation target in 1851 with zero gridded irrigated area, while
  # 2010 has full irrigated cell support.
  fix <- list(
    country_areas = tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
      1851L, "CYP-1850-1960", 15L,             5000,               3495,
      2010L, "ESP-1800-2025", 15L,             200,                50
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
      33.25, 35.25, 15L,             1,
      0.25,  40.25, 15L,             1
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha, ~irrigated_ha,
      33.25, 35.25, 1851L, 6000,         0,
      0.25,  40.25, 2010L, 400,          100
    ),
    country_grid = tibble::tribble(
      ~lon,  ~lat,  ~polity_code,    ~cell_area_frac, ~start_year, ~end_year,
      33.25, 35.25, "CYP-1850-1960", 1,               1850L,       1960L,
      33.25, 35.25, "CYP-1975-2025", 1,               1975L,       2025L,
      0.25,  40.25, "ESP-1800-2025", 1,               1800L,       2025L
    )
  )

  # Requesting 2010 must succeed without tripping over 1851.
  out_2010 <- .run_polity_crop(fix, config = list(years = 2010L))
  testthat::expect_identical(unique(out_2010$year), 2010L)
  testthat::expect_identical(unique(out_2010$polity_code), "ESP-1800-2025")
  testthat::expect_equal(out_2010$irrigated_ha, 50, tolerance = 1e-12)
  testthat::expect_equal(out_2010$rainfed_ha, 150, tolerance = 1e-12)

  # Requesting 1851 (or all years) still aborts on the un-irrigated 1851 target.
  testthat::expect_error(
    .run_polity_crop(fix, config = list(years = 1851L)),
    class = "whep_polity_input_irrigation"
  )
  testthat::expect_error(
    .run_polity_crop(fix),
    class = "whep_polity_input_irrigation"
  )

  # Direct helper respects optional `years`, handles zero positive targets, and
  # aborts when positive targets sit in a year missing from gridded_cropland.
  testthat::expect_no_error(whep:::.check_polity_prepared_water(
    fix,
    years = 2010L
  ))
  testthat::expect_error(
    whep:::.check_polity_prepared_water(fix, years = 1851L),
    class = "whep_polity_input_irrigation"
  )
  no_irrig <- fix
  no_irrig$country_areas$irrigated_area_ha <- 0
  testthat::expect_no_error(whep:::.check_polity_prepared_water(no_irrig))
  missing_year <- fix
  missing_year$country_areas <- dplyr::filter(
    fix$country_areas,
    .data$year == 2010L
  )
  missing_year$gridded_cropland <- dplyr::filter(
    fix$gridded_cropland,
    .data$year == 1851L
  )
  testthat::expect_error(
    whep:::.check_polity_prepared_water(missing_year),
    class = "whep_polity_input_irrigation"
  )
  testthat::expect_error(
    whep:::.check_polity_prepared_water(missing_year, years = 2010L),
    class = "whep_polity_input_measure"
  )
})

testthat::test_that("dual-key national pin runs cleanly on legacy area_code-only grid", {
  # A national pin carrying BOTH polity_code and area_code paired with a legacy
  # area_code-only grid gracefully falls back to the grid's area_code key,
  # while a polity_code-only national table still aborts.
  legacy <- list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2000L,         1L,             15L,                 30,
      2000L,         2L,             15L,                 70
    ),
    crop_patterns = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 0.25,             15L,                 1,
      0.75, 0.25,             15L,                 1
    ),
    gridded_cropland = tibble::tribble(
      ~lon, ~lat, ~year, ~cropland_ha,
      0.25, 0.25, 2000L,          100,
      0.75, 0.25, 2000L,          100
    ),
    country_grid = tibble::tribble(
      ~lon, ~lat, ~area_code, ~cell_area_frac,
      0.25, 0.25,         1L,               1,
      0.75, 0.25,         2L,               1
    )
  )
  dual <- legacy
  dual$country_areas$polity_code <- c("ARM-1991-2025", "AFG-1919-2025")

  expected <- suppressMessages(.run_polity_crop(legacy))
  got <- suppressMessages(.run_polity_crop(dual))
  testthat::expect_equal(got, expected, tolerance = 1e-12)
  testthat::expect_true("area_code" %in% names(got))

  # Pure polity_code national (no area_code) on area_code-only grid still aborts.
  polity_only <- dual
  polity_only$country_areas <- dplyr::select(
    polity_only$country_areas,
    -"area_code"
  )
  testthat::expect_error(
    .run_polity_crop(polity_only),
    class = "whep_polity_key"
  )
})
