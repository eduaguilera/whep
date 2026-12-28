# Tests for build_ag_land_support(), the native producer of the agricultural
# land support the gridded nitrogen balance allocates its non-crop inputs over.

.alsf_cell_polity <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~polity_frac,
    0.25, 50.25, "AUS-1901-2025", 1,
    0.75, 50.25, "AUS-1901-2025", 0.6,
    0.75, 50.25, "BWA-1966-2025", 0.4
  )
}

# Two LUH2 cropland classes in one cell: 600 + 400 = 1000 physical hectares.
.alsf_type_cropland <- function() {
  tibble::tribble(
    ~lon,
    ~lat,
    ~year,
    ~luh2_type,
    ~type_ha,
    0.25,
    50.25,
    2010L,
    "c3ann",
    600,
    0.25,
    50.25,
    2010L,
    "c3nfx",
    400,
    0.75,
    50.25,
    2010L,
    "c3ann",
    500
  )
}

# The crop allocation the composition comes from (R/crop_allocation.R): in
# polity 10, wheat (15) on both cells 3:1 and barley (44) on the first only;
# in polity 20, wheat on the border cell. With the national harvested areas
# below the first cell holds 900 ha of wheat and 300 of barley -- 1200 ha of
# harvested area on 1000 physical ha, a multicropping cell that must
# apportion, never inflate, the physical hectares. 277 is the out-of-span
# fixture's polity.
.alsf_allocation <- function(years = c(2010L, 2011L)) {
  weights <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~crop_area_ha, ~area_weight,
    0.25, 50.25, "AUS-1901-2025", 15L,             900,           0.75,
    0.75, 50.25, "AUS-1901-2025", 15L,             300,           0.25,
    0.25, 50.25, "AUS-1901-2025", 44L,             300,           1,
    0.75, 50.25, "BWA-1966-2025", 15L,             100,           1,
    0.25, 50.25, "SSD-2011-2025", 15L,             900,           1
  )
  fallback <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~cropland_weight,
    0.25, 50.25, "AUS-1901-2025", 0.8,
    0.75, 50.25, "AUS-1901-2025", 0.2,
    0.75, 50.25, "BWA-1966-2025", 1,
    0.25, 50.25, "SSD-2011-2025", 1
  )
  list(
    weights = tidyr::expand_grid(weights, year = years),
    fallback = tidyr::expand_grid(fallback, year = years)
  )
}

.alsf_harvested_area <- function(years = c(2010L, 2011L)) {
  tibble::tribble(
    ~polity_code,    ~item_prod_code, ~faostat_area_ha,
    "AUS-1901-2025", 15L,             1200,
    "AUS-1901-2025", 44L,             300,
    "BWA-1966-2025", 15L,             100,
    "SSD-2011-2025", 15L,             900
  ) |>
    tidyr::expand_grid(year = years)
}

.alsf_gridded_pasture <- function() {
  tibble::tribble(
    ~lon,
    ~lat,
    ~year,
    ~pasture_ha,
    ~rangeland_ha,
    0.25,
    50.25,
    2010L,
    900,
    100,
    0.75,
    50.25,
    2010L,
    400,
    600
  )
}

.alsf_states <- function() {
  tibble::tribble(
    ~lon,
    ~lat,
    ~year,
    ~land_use,
    ~fraction,
    0.25,
    50.25,
    2010L,
    "pastr",
    0.01,
    0.75,
    50.25,
    2010L,
    "range",
    0.02
  )
}

.alsf_empty_grassland <- function() {
  tibble::tibble(
    lon = double(),
    lat = double(),
    polity_code = character(),
    year = integer(),
    area_ha = double()
  )
}

.alsf_data <- function() {
  list(
    cell_polity = .alsf_cell_polity(),
    type_cropland = .alsf_type_cropland(),
    crop_allocation = .alsf_allocation(),
    harvested_area = .alsf_harvested_area(),
    gridded_pasture = .alsf_gridded_pasture(),
    states = .alsf_states()
  )
}

testthat::test_that("the example fixture matches the documented contract", {
  out <- whep::build_ag_land_support(example = TRUE)
  testthat::expect_s3_class(out, "tbl_df")
  # The reporting-polity columns are part of the contract (whep#424), and they
  # lead the frame because that is where the attach helper puts the key.
  testthat::expect_named(
    out,
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "lon",
      "lat",
      "item_cbs_code",
      "land_use",
      "area_ha",
      "surface_source"
    )
  )
  testthat::expect_true(all(out$area_ha > 0))
  testthat::expect_setequal(out$land_use, c("cropland", "grassland"))
  testthat::expect_named(
    attr(out, "whep_surface_source"),
    c("type_cropland", "crop_allocation", "grassland")
  )
})

testthat::test_that("physical cropland area is apportioned, never inflated", {
  out <- whep::build_ag_land_support(data = .alsf_data())
  cropland <- dplyr::filter(out, .data$land_use == "cropland")
  # 1000 ha (whole) + 500 ha (split 0.6/0.4 across two polities) = 1500 ha,
  # NOT the 1200 + 400 harvested hectares the allocation places there.
  testthat::expect_equal(sum(cropland$area_ha), 1500)
  cell_one <- dplyr::filter(cropland, .data$lon == 0.25)
  testthat::expect_equal(sum(cell_one$area_ha), 1000)
})

testthat::test_that("the crop allocation sets the composition of the cell", {
  out <- whep::build_ag_land_support(data = .alsf_data())
  cell_one <- out |>
    dplyr::filter(.data$lon == 0.25, .data$land_use == "cropland") |>
    dplyr::arrange(.data$item_cbs_code)
  # 900 ha wheat / 300 ha barley normalise to 0.75 / 0.25 of the 1000
  # physical ha.
  testthat::expect_equal(cell_one$item_cbs_code, c(2511L, 2513L))
  testthat::expect_equal(cell_one$area_ha, c(750, 250))
})

testthat::test_that("a border cell is split by polity_frac", {
  out <- whep::build_ag_land_support(data = .alsf_data())
  border <- out |>
    dplyr::filter(.data$lon == 0.75, .data$land_use == "cropland") |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(
    border$polity_code,
    c("AUS-1901-2025", "BWA-1966-2025")
  )
  testthat::expect_equal(border$area_ha, c(300, 200))
})

testthat::test_that("grassland support is all carried on CBS 3000", {
  out <- whep::build_ag_land_support(data = .alsf_data())
  grass <- dplyr::filter(out, .data$land_use == "grassland") |>
    dplyr::arrange(.data$lon, .data$polity_code)
  testthat::expect_setequal(grass$item_cbs_code, 3000L)
  # pasture_ha + rangeland_ha, split by polity_frac: 1000 whole, then 1000
  # shared 60/40. Pasture and rangeland are pooled, no class inferred.
  testthat::expect_equal(grass$area_ha, c(1000, 600, 400))
})

testthat::test_that("the luh2 grassland source stays selectable", {
  out <- whep::build_ag_land_support(
    grassland = "luh2",
    data = .alsf_data()
  )
  grass <- dplyr::filter(out, .data$land_use == "grassland")
  testthat::expect_setequal(grass$item_cbs_code, 3000L)
  # 0.01 of a cell at 50.25 degrees, plus 0.02 of the border cell split 60/40.
  # The absolute areas follow the spherical cell-area formula, not the
  # gridded_pasture hectares the default source reads.
  testthat::expect_equal(
    sum(grass$area_ha),
    0.03 * whep:::.cell_area_ha_lat(50.25),
    tolerance = 1e-8
  )
})

testthat::test_that("grassland = 'none' returns cropland-only support", {
  out <- whep::build_ag_land_support(grassland = "none", data = .alsf_data())
  testthat::expect_setequal(out$land_use, "cropland")
})

testthat::test_that("years filter the support without touching composition", {
  data <- .alsf_data()
  data$type_cropland <- dplyr::bind_rows(
    data$type_cropland,
    tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      year = 2011L,
      luh2_type = "c3ann",
      type_ha = 800
    )
  )
  data$gridded_pasture <- dplyr::bind_rows(
    data$gridded_pasture,
    tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      year = 2011L,
      pasture_ha = 700,
      rangeland_ha = 0
    )
  )
  out <- whep::build_ag_land_support(years = 2011L, data = data)
  testthat::expect_setequal(out$year, 2011L)
  testthat::expect_equal(
    sum(out$area_ha[out$land_use == "cropland"]),
    800
  )
})

testthat::test_that("years without grassland coverage warn and keep cropland", {
  data <- .alsf_data()
  data$grassland_ha <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AUS-1901-2025",
    year = 1999L,
    area_ha = 100
  )
  data$states <- NULL
  testthat::expect_warning(
    out <- whep::build_ag_land_support(data = data),
    "grassland support"
  )
  testthat::expect_setequal(out$land_use, "cropland")
})

testthat::test_that("cropland cells with no allocated crop warn, not vanish", {
  data <- .alsf_data()
  # Cropland in the first cell, where the allocation places no crop of
  # AUS-1901-2025 and its cropland support holds no cell either.
  data$type_cropland <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2010L,
    luh2_type = "c3ann",
    type_ha = 900
  )
  data$cell_polity <- dplyr::filter(.alsf_cell_polity(), .data$lon == 0.25)
  data$crop_allocation <- list(
    weights = dplyr::filter(
      .alsf_allocation()$weights,
      .data$polity_code == "BWA-1966-2025"
    ),
    fallback = dplyr::filter(
      .alsf_allocation()$fallback,
      .data$polity_code == "BWA-1966-2025"
    )
  )
  data$states <- NULL
  data$grassland_ha <- .alsf_empty_grassland()
  testthat::expect_warning(
    out <- whep::build_ag_land_support(data = data),
    "no crop in the crop allocation"
  )
  testthat::expect_equal(nrow(out), 0L)
})

# ---- polity_validity (#675) -------------------------------------------

# The same fixture re-keyed onto South Sudan (SSD-2011-2025), whose
# polity postdates the fixture's 2010 year.
.alsf_out_of_span_data <- function() {
  data <- .alsf_data()
  data$cell_polity <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~polity_frac,
    0.25, 50.25, "SSD-2011-2025", 1
  )
  data
}

testthat::test_that("build_ag_land_support names an anachronistic polity", {
  testthat::expect_warning(
    out <- whep::build_ag_land_support(data = .alsf_out_of_span_data()),
    "did not exist in that row's year"
  )

  testthat::expect_gt(nrow(out), 0L)
  testthat::expect_true(all(out$reporting_polity_code == "SSD-2011-2025"))
})

testthat::test_that("build_ag_land_support honours drop and flag", {
  testthat::expect_warning(
    dropped <- whep::build_ag_land_support(
      data = .alsf_out_of_span_data(),
      polity_validity = "drop"
    )
  )
  testthat::expect_warning(
    flagged <- whep::build_ag_land_support(
      data = .alsf_out_of_span_data(),
      polity_validity = "flag"
    )
  )

  testthat::expect_equal(nrow(dropped), 0L)
  testthat::expect_true(all(flagged$reporting_polity_out_of_span))
})

testthat::test_that("build_ag_land_support is silent on an in-span polity", {
  testthat::expect_no_warning(
    whep::build_ag_land_support(data = .alsf_data())
  )
})

# ---- Policy 11 (#1674): pure polity_code execution and parity ---------------

.alsf_polity_data <- function(years = c(2010L, 2011L)) {
  .alsf_data()
}

.alsf_legacy_data <- function(years = c(2010L, 2011L)) {
  cell_polity <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~polity_frac,
    0.25, 50.25, 10L,        1,
    0.75, 50.25, 10L,        0.6,
    0.75, 50.25, 20L,        0.4
  )
  weights <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~item_prod_code, ~crop_area_ha, ~area_weight,
    0.25, 50.25, 10L,        15L,             900,           0.75,
    0.75, 50.25, 10L,        15L,             300,           0.25,
    0.25, 50.25, 10L,        44L,             300,           1,
    0.75, 50.25, 20L,        15L,             100,           1,
    0.25, 50.25, 277L,       15L,             900,           1
  )
  fallback <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~cropland_weight,
    0.25, 50.25, 10L,        0.8,
    0.75, 50.25, 10L,        0.2,
    0.75, 50.25, 20L,        1,
    0.25, 50.25, 277L,       1
  )
  harvested <- tibble::tribble(
    ~area_code, ~item_prod_code, ~faostat_area_ha,
    10L,        15L,             1200,
    10L,        44L,             300,
    20L,        15L,             100,
    277L,       15L,             900
  ) |>
    tidyr::expand_grid(year = years)
  list(
    cell_polity = cell_polity,
    type_cropland = .alsf_type_cropland(),
    crop_allocation = list(
      weights = tidyr::expand_grid(weights, year = years),
      fallback = tidyr::expand_grid(fallback, year = years)
    ),
    harvested_area = harvested,
    gridded_pasture = .alsf_gridded_pasture(),
    states = .alsf_states()
  )
}

testthat::test_that("build_ag_land_support runs pure polity_code with exact parity", {
  testthat::skip_if_not_installed("pointblank")
  testthat::with_mocked_bindings(
    {
      for (grass_src in c("gridded_pasture", "luh2", "none")) {
        native <- whep::build_ag_land_support(
          grassland = grass_src,
          data = .alsf_polity_data()
        )
        testthat::expect_false("area_code" %in% names(native))
        testthat::expect_false("polity_area_code" %in% names(native))
        pointblank::expect_col_exists(
          native,
          c(
            "year",
            "polity_code",
            "reporting_polity_code",
            "reporting_polity_name",
            "reporting_polity_has_geometry",
            "lon",
            "lat",
            "item_cbs_code",
            "land_use",
            "area_ha"
          )
        )
        testthat::expect_identical(
          native$polity_code,
          native$reporting_polity_code
        )
      }
    },
    add_polity_code = function(...) {
      cli::cli_abort("area_code lookup must not run on polity_code inputs")
    },
    .package = "whep"
  )

  # Boundary-1 area_code entry shim resolves to native polity_code with exact parity.
  for (grass_src in c("gridded_pasture", "luh2", "none")) {
    native <- whep::build_ag_land_support(
      grassland = grass_src,
      data = .alsf_polity_data()
    )
    from_area <- whep::build_ag_land_support(
      grassland = grass_src,
      data = .alsf_legacy_data()
    )
    testthat::expect_false("area_code" %in% names(from_area))
    testthat::expect_identical(native, from_area)
  }
})

testthat::test_that("pure polity_code supports primary_prod, year-aware grid, and validity", {
  # Derive harvested_area from pure polity_code primary_prod + year-aware grid.
  data <- .alsf_polity_data()
  data$harvested_area <- NULL
  data$primary_prod <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit, ~year, ~value,
    "AUS-1901-2025", "15",            2511L,          NA_character_,   "ha",  2010L, 1200,
    "AUS-1901-2025", "44",            2513L,          NA_character_,   "ha",  2010L, 300,
    "BWA-1966-2025", "15",            2511L,          NA_character_,   "ha",  2010L, 100
  )
  data$cell_polity <- dplyr::mutate(data$cell_polity, year = 2010L)
  out_pp <- whep::build_ag_land_support(data = data)
  out_ref <- whep::build_ag_land_support(data = .alsf_polity_data())
  testthat::expect_false("area_code" %in% names(out_pp))
  testthat::expect_equal(out_pp, out_ref)

  # Native polity_validity ("keep", "flag", "drop") on out-of-span SSD in 2010.
  oos_data <- .alsf_polity_data()
  oos_data$cell_polity <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~polity_frac,
    0.25, 50.25, "SSD-2011-2025", 1
  )
  testthat::expect_warning(
    kept <- whep::build_ag_land_support(data = oos_data),
    "did not exist in that row's year"
  )
  testthat::expect_false("area_code" %in% names(kept))
  testthat::expect_gt(nrow(kept), 0L)
  testthat::expect_warning(
    dropped <- whep::build_ag_land_support(
      data = oos_data,
      polity_validity = "drop"
    )
  )
  testthat::expect_equal(nrow(dropped), 0L)
  testthat::expect_warning(
    flagged <- whep::build_ag_land_support(
      data = oos_data,
      polity_validity = "flag"
    )
  )
  testthat::expect_true(all(flagged$reporting_polity_out_of_span))

  # In-span native call with flag is silent and marks FALSE.
  testthat::expect_no_warning(
    in_span_flag <- whep::build_ag_land_support(
      data = .alsf_polity_data(),
      polity_validity = "flag"
    )
  )
  testthat::expect_true(all(!in_span_flag$reporting_polity_out_of_span))

  # Failure branch: cell_polity without either polity_code or area_code aborts.
  bad_data <- .alsf_polity_data()
  bad_data$cell_polity <- dplyr::select(bad_data$cell_polity, -"polity_code")
  testthat::expect_error(
    whep::build_ag_land_support(data = bad_data),
    class = "whep_missing_polity_key"
  )
})

testthat::test_that(".als_finalise returns a clean tibble without .internal.selfref and handles edge cases", {
  out <- whep::build_ag_land_support(data = .alsf_polity_data())
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_null(attr(out, ".internal.selfref"))

  # Duplicate rows sum cleanly and non-positive/NA rows are dropped.
  crop <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~land_use,  ~area_ha,
    0.25, 50.25, "AUS-1901-2025", 2511L,          2010L, "cropland", 100,
    0.25, 50.25, "AUS-1901-2025", 2511L,          2010L, "cropland", 50,
    0.25, 50.25, "AUS-1901-2025", 2513L,          2010L, "cropland", 0,
    0.25, 50.25, NA_character_,   2511L,          2010L, "cropland", 200
  )
  fin <- whep:::.als_finalise(crop, whep:::.als_empty())
  testthat::expect_s3_class(fin, "tbl_df")
  testthat::expect_null(attr(fin, ".internal.selfref"))
  testthat::expect_equal(nrow(fin), 1L)
  testthat::expect_equal(fin$area_ha, 150, tolerance = 1e-12)

  # Empty inputs return empty canonical schema.
  fin_empty <- whep:::.als_finalise(whep:::.als_empty(), whep:::.als_empty())
  testthat::expect_s3_class(fin_empty, "tbl_df")
  testthat::expect_equal(nrow(fin_empty), 0L)
})

# ---- Unified LUH2 beyond_horizon policy (#1822) -----------------------------

.alsf_2022_2023_data <- function() {
  years <- c(2022L, 2023L)
  type_cropland <- tibble::tribble(
    ~lon, ~lat,  ~year, ~luh2_type, ~type_ha,
    0.25, 50.25, 2022L, "c3ann",    600,
    0.25, 50.25, 2022L, "c3nfx",    400,
    0.75, 50.25, 2022L, "c3ann",    500,
    0.25, 50.25, 2023L, "c3ann",    700,
    0.25, 50.25, 2023L, "c3nfx",    400,
    0.75, 50.25, 2023L, "c3ann",    550
  )
  states <- tibble::tribble(
    ~lon, ~lat,  ~year, ~land_use, ~fraction,
    0.25, 50.25, 2022L, "pastr",   0.01,
    0.75, 50.25, 2022L, "range",   0.02
  )
  list(
    cell_polity = .alsf_cell_polity(),
    type_cropland = type_cropland,
    crop_allocation = .alsf_allocation(years = years),
    harvested_area = .alsf_harvested_area(years = years),
    states = states
  )
}

testthat::test_that("build_ag_land_support aborts on 2023 LUH2 grassland by default (#1822)", {
  data <- .alsf_2022_2023_data()

  err <- testthat::expect_error(
    whep::build_ag_land_support(
      years = 2023L,
      grassland = "luh2",
      data = data
    ),
    class = "whep_luh2_horizon"
  )
  testthat::expect_match(conditionMessage(err), "2023")
  testthat::expect_match(conditionMessage(err), "2022")

  # Mixed 2022:2023 also aborts instead of leaving 2023 cropland-only.
  testthat::expect_error(
    whep::build_ag_land_support(
      years = 2022:2023,
      grassland = "luh2",
      data = data
    ),
    class = "whep_luh2_horizon"
  )
})

testthat::test_that("build_ag_land_support holds 2022 LUH2 grassland under hold_last (#1822)", {
  data <- .alsf_2022_2023_data()

  warns <- character()
  out <- withCallingHandlers(
    whep::build_ag_land_support(
      years = 2022:2023,
      grassland = "luh2",
      beyond_horizon = "hold_last",
      data = data
    ),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  # Emits the LUH2 horizon warning naming 2023 and 2022, and NO grassland-gap warning.
  testthat::expect_true(any(grepl("2023", warns) & grepl("2022", warns)))
  testthat::expect_false(any(grepl("No gridded grassland support", warns)))

  grass22 <- dplyr::filter(
    out,
    .data$year == 2022L,
    .data$land_use == "grassland"
  ) |>
    dplyr::arrange(.data$lon, .data$polity_code)
  grass23 <- dplyr::filter(
    out,
    .data$year == 2023L,
    .data$land_use == "grassland"
  ) |>
    dplyr::arrange(.data$lon, .data$polity_code)
  crop23 <- dplyr::filter(
    out,
    .data$year == 2023L,
    .data$land_use == "cropland"
  )

  testthat::expect_gt(nrow(grass23), 0L)
  testthat::expect_equal(grass23$area_ha, grass22$area_ha, tolerance = 1e-12)
  # Cropland in 2023 uses 2023's own type_cropland (700 + 400 + 550 = 1650 ha).
  testthat::expect_equal(sum(crop23$area_ha), 1650)
  testthat::expect_equal(attr(out, "held_years"), 2023L)

  # In-horizon year stays silent and records empty held_years.
  in_range <- testthat::expect_no_warning(
    whep::build_ag_land_support(
      years = 2022L,
      grassland = "luh2",
      data = data
    )
  )
  testthat::expect_equal(attr(in_range, "held_years"), integer(0L))
})

testthat::test_that("build_ag_land_support NetCDF LUH2 path forwards beyond_horizon and provenance (#1822)", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  lon <- c(0.125, 0.375, 0.625, 0.875)
  lat <- c(50.375, 50.125)
  states_names <- c(
    "c3ann",
    "c4ann",
    "c3per",
    "c4per",
    "c3nfx",
    "pastr",
    "range",
    "primf",
    "secdf",
    "primn",
    "secdn",
    "urban"
  )
  dim_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon)
  dim_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat)
  dim_time <- ncdf4::ncdim_def("time", "years since 850-1-1", 0)
  vars <- lapply(states_names, \(s) {
    ncdf4::ncvar_def(s, "1", list(dim_lon, dim_lat, dim_time), missval = 1e20)
  })
  nc_path <- file.path(dir, "states.nc")
  nc <- ncdf4::nc_create(nc_path, vars)
  for (s in states_names) {
    val <- if (s == "pastr") 0.05 else 0.01
    ncdf4::ncvar_put(nc, s, array(val, dim = c(length(lon), length(lat), 1L)))
  }
  ncdf4::ncatt_put(nc, 0, "source_id", "UofMD-landState-LUH2-GCB2022")
  ncdf4::nc_close(nc)

  data <- list(
    cell_polity = .alsf_cell_polity(),
    type_cropland = tibble::tribble(
      ~lon, ~lat,  ~year, ~luh2_type, ~type_ha,
      0.25, 50.25, 850L,  "c3ann",    500,
      0.25, 50.25, 851L,  "c3ann",    600
    ),
    crop_allocation = .alsf_allocation(years = c(850L, 851L)),
    harvested_area = .alsf_harvested_area(years = c(850L, 851L))
  )

  testthat::local_mocked_bindings(
    .luh2_local_states_nc = function() nc_path,
    .package = "whep"
  )

  testthat::expect_error(
    whep::build_ag_land_support(
      years = c(850L, 851L),
      grassland = "luh2",
      polity_validity = "keep",
      data = data
    ),
    class = "whep_luh2_horizon"
  )

  out <- suppressWarnings(
    whep::build_ag_land_support(
      years = c(850L, 851L),
      grassland = "luh2",
      polity_validity = "keep",
      beyond_horizon = "hold_last",
      data = data
    )
  )
  g850 <- dplyr::filter(out, .data$year == 850L, .data$land_use == "grassland")
  g851 <- dplyr::filter(out, .data$year == 851L, .data$land_use == "grassland")
  testthat::expect_gt(nrow(g851), 0L)
  testthat::expect_equal(g851$area_ha, g850$area_ha, tolerance = 1e-12)
  testthat::expect_equal(attr(out, "held_years"), 851L)
  testthat::expect_equal(whep::get_provenance(out)$held_years[[1L]], 851L)
  testthat::expect_match(
    attr(out, "whep_surface_source")[["grassland"]],
    "^luh2:local:UofMD-landState-LUH2-GCB2022$"
  )
})

# ---- Surface provenance stamping and crop-area coverage guard (#1539) -------

.alsf_strip_source <- function(tbl) {
  out <- dplyr::select(tbl, -"surface_source")
  attr(out, "whep_surface_source") <- NULL
  out
}

testthat::test_that("build_ag_land_support stamps pin vs override provenance with zero numeric drift (#1539)", {
  withr::local_envvar(
    WHEP_TYPE_CROPLAND_PATH = "",
    WHEP_GRIDDED_PASTURE_PATH = "",
    PINS_CACHE_DIR = withr::local_tempdir()
  )
  tc_ver <- whep::whep_inputs$version[
    whep::whep_inputs$alias == "spatialize-type-cropland"
  ]
  gp_ver <- whep::whep_inputs$version[
    whep::whep_inputs$alias == "spatialize-gridded-pasture"
  ]
  cp_ver <- whep::whep_inputs$version[
    whep::whep_inputs$alias == "spatialize-crop-patterns"
  ]

  # 1. Supplied in-memory inputs stamp "supplied" cleanly.
  sup <- whep::build_ag_land_support(data = .alsf_data())
  testthat::expect_identical(
    attr(sup, "whep_surface_source"),
    c(
      type_cropland = "supplied",
      crop_allocation = "supplied",
      grassland = "supplied"
    )
  )
  testthat::expect_true(all(
    sup$surface_source ==
      "type_cropland=supplied; crop_allocation=supplied; grassland=supplied"
  ))

  # 2. Pinned readers stamp pin:<alias>@<version> for type_cropland,
  # gridded_pasture, and crop_allocation (spatialize-crop-patterns).
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) {
      if (file_alias == "spatialize-type-cropland") {
        .alsf_type_cropland()
      } else if (file_alias == "spatialize-gridded-pasture") {
        .alsf_gridded_pasture()
      } else {
        cli::cli_abort("Unexpected pin alias: {file_alias}")
      }
    },
    .crop_allocation = function(years, cell_polity, data = list(), ...) {
      .alsf_allocation(years = years)
    },
    .package = "whep"
  )
  pin_data <- list(
    cell_polity = .alsf_cell_polity(),
    harvested_area = .alsf_harvested_area()
  )
  from_pin <- testthat::expect_no_warning(
    whep::build_ag_land_support(years = 2010L, data = pin_data)
  )
  expected_pin_src <- c(
    type_cropland = paste0("pin:spatialize-type-cropland@", tc_ver),
    crop_allocation = paste0("pin:spatialize-crop-patterns@", cp_ver),
    grassland = paste0("pin:spatialize-gridded-pasture@", gp_ver)
  )
  testthat::expect_identical(
    attr(from_pin, "whep_surface_source"),
    expected_pin_src
  )
  testthat::expect_true(all(
    grepl(
      paste0("pin:spatialize-type-cropland@", tc_ver),
      from_pin$surface_source,
      fixed = TRUE
    ) &
      grepl(
        paste0("pin:spatialize-crop-patterns@", cp_ver),
        from_pin$surface_source,
        fixed = TRUE
      ) &
      grepl(
        paste0("pin:spatialize-gridded-pasture@", gp_ver),
        from_pin$surface_source,
        fixed = TRUE
      )
  ))

  # 3. Local overrides warn and stamp override:<path>, with bit-for-bit
  # identical numeric values when the parquet contents match the pin.
  tc_path <- withr::local_tempfile(fileext = ".parquet")
  gp_path <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(.alsf_type_cropland(), tc_path)
  nanoparquet::write_parquet(.alsf_gridded_pasture(), gp_path)
  withr::local_envvar(
    WHEP_TYPE_CROPLAND_PATH = tc_path,
    WHEP_GRIDDED_PASTURE_PATH = gp_path
  )
  warns <- list()
  from_override <- withCallingHandlers(
    whep::build_ag_land_support(years = 2010L, data = pin_data),
    warning = function(w) {
      warns <<- c(warns, list(w))
      invokeRestart("muffleWarning")
    }
  )
  active <- Filter(\(w) inherits(w, "whep_override_surface_active"), warns)
  testthat::expect_length(active, 2L)
  testthat::expect_identical(
    attr(from_override, "whep_surface_source"),
    c(
      type_cropland = paste0("override:", tc_path),
      crop_allocation = paste0("pin:spatialize-crop-patterns@", cp_ver),
      grassland = paste0("override:", gp_path)
    )
  )
  testthat::expect_identical(
    .alsf_strip_source(from_override),
    .alsf_strip_source(from_pin)
  )
  testthat::expect_identical(
    .alsf_strip_source(from_pin),
    .alsf_strip_source(sup)
  )

  # 4. grassland = "none" stamps grassland=none.
  no_grass <- whep::build_ag_land_support(
    grassland = "none",
    data = .alsf_data()
  )
  testthat::expect_identical(
    attr(no_grass, "whep_surface_source")[["grassland"]],
    "none"
  )
})

testthat::test_that("check_crop_area_coverage catches #1539 zero-area crop N keys", {
  # Reproduces whep#1539: barley (2513), fodder legumes (2001), fodder mix
  # (2003), flax (772) and coconuts (248) carry 10.38 Tg N across two polities,
  # while land support only covers wheat (2511) and Coconuts - Incl Copra (2560)
  # plus an explicit area_ha = 0 row for flax.
  n_inputs <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~fert_type,  ~n_input_t,
    0.25, 50.25, "AUS-1901-2025", 2511L,          2010L, "synthetic", 200e6,
    0.25, 50.25, "AUS-1901-2025", 2513L,          2010L, "synthetic", 3.00e6,
    0.25, 50.25, "AUS-1901-2025", 2513L,          2010L, "bnf",       0.50e6,
    0.25, 50.25, "AUS-1901-2025", 2001L,          2010L, "bnf",       3.88e6,
    0.75, 50.25, "BWA-1966-2025", 2003L,          2010L, "manure",    1.50e6,
    0.75, 50.25, "BWA-1966-2025", 772L,           2010L, "synthetic", 0.50e6,
    0.75, 50.25, "BWA-1966-2025", 248L,           2010L, "synthetic", 1.00e6,
    0.25, 50.25, "AUS-1901-2025", 3000L,          2010L, "excreta",   50e6,
    0.25, 50.25, "AUS-1901-2025", NA_integer_,    2010L, "human",     10e6
  )
  support <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~land_use,   ~area_ha,
    0.25, 50.25, "AUS-1901-2025", 2511L,          2010L, "cropland",  1000,
    0.75, 50.25, "BWA-1966-2025", 2560L,          2010L, "cropland",  12.7e6,
    0.75, 50.25, "BWA-1966-2025", 772L,           2010L, "cropland",  0,
    0.25, 50.25, "AUS-1901-2025", 3000L,          2010L, "grassland", 5000
  )

  w <- testthat::expect_warning(
    diag <- whep::check_crop_area_coverage(n_inputs, support),
    class = "whep_crop_area_zero_with_n"
  )
  testthat::expect_s3_class(diag, "tbl_df")
  testthat::expect_named(
    diag,
    c(
      "polity_code",
      "item_cbs_code",
      "year",
      "n_input_t",
      "n_input_tg",
      "area_ha"
    )
  )
  testthat::expect_equal(nrow(diag), 5L)
  testthat::expect_setequal(
    diag$item_cbs_code,
    c(248L, 772L, 2001L, 2003L, 2513L)
  )
  testthat::expect_equal(sum(diag$n_input_t), 10.38e6)
  testthat::expect_equal(sum(diag$n_input_tg), 10.38)
  testthat::expect_true(all(diag$area_ha == 0))

  testthat::expect_equal(w$n_polities, 2L)
  testthat::expect_equal(w$n_keys, 5L)
  testthat::expect_equal(w$n_input_t, 10.38e6)
  testthat::expect_equal(w$n_input_tg, 10.38)
  testthat::expect_identical(
    w$affected_items,
    c(248L, 772L, 2001L, 2003L, 2513L)
  )
  msg <- conditionMessage(w)
  testthat::expect_match(msg, "10\\.38 Tg N")
  testthat::expect_match(msg, "2 polities")
  for (code in c("248", "772", "2001", "2003", "2513")) {
    testthat::expect_match(msg, code)
  }

  # action = "abort" turns the guard into a hard stop with the same class.
  testthat::expect_error(
    whep::check_crop_area_coverage(n_inputs, support, action = "abort"),
    class = "whep_crop_area_zero_with_n"
  )
})

testthat::test_that("check_crop_area_coverage is silent when covered and respects tol, item_prod_code, and edge cases", {
  n_inputs <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~n_input_t,
    0.25, 50.25, "AUS-1901-2025", 2511L,          2010L, 100,
    0.75, 50.25, "AUS-1901-2025", 2511L,          2010L, 50,
    0.25, 50.25, "AUS-1901-2025", 2513L,          2010L, 1e-9,
    0.25, 50.25, "AUS-1901-2025", 3000L,          2010L, 500
  )
  support <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~land_use,  ~area_ha,
    0.25, 50.25, "AUS-1901-2025", 2511L,          2010L, "cropland", 750
  )

  # Barley dust (1e-9 t N) is caught at tol = 0 and ignored at tol = 1e-6.
  testthat::expect_warning(
    whep::check_crop_area_coverage(n_inputs, support, tol = 0),
    class = "whep_crop_area_zero_with_n"
  )
  clean <- testthat::expect_no_warning(
    whep::check_crop_area_coverage(n_inputs, support, tol = 1e-6)
  )
  testthat::expect_equal(nrow(clean), 0L)
  testthat::expect_named(
    clean,
    c(
      "polity_code",
      "item_cbs_code",
      "year",
      "n_input_t",
      "n_input_tg",
      "area_ha"
    )
  )

  # item_prod_code on both sides works directly (and accepts n_t column).
  n_prod <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year, ~n_t,
    "AUS-1901-2025", 15L,             2010L, 100,
    "AUS-1901-2025", 44L,             2010L, 25
  )
  sup_prod <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year, ~area_ha,
    "AUS-1901-2025", 15L,             2010L, 500
  )
  w_prod <- testthat::expect_warning(
    d_prod <- whep::check_crop_area_coverage(n_prod, sup_prod),
    class = "whep_crop_area_zero_with_n"
  )
  testthat::expect_identical(w_prod$affected_items, 44L)
  testthat::expect_identical(d_prod$item_prod_code, 44L)
  testthat::expect_equal(d_prod$n_input_t, 25)

  # item_prod_code on n_inputs maps to item_cbs_code on ag_land_support.
  w_cross <- testthat::expect_warning(
    d_cross <- whep::check_crop_area_coverage(n_prod, support),
    class = "whep_crop_area_zero_with_n"
  )
  testthat::expect_identical(w_cross$affected_items, 2513L)
  testthat::expect_identical(d_cross$item_cbs_code, 2513L)

  # Zero-row n_inputs is silent; zero-row support with positive N warns!
  empty_n <- n_inputs[0L, ]
  res_empty_n <- testthat::expect_no_warning(
    whep::check_crop_area_coverage(empty_n, support)
  )
  testthat::expect_equal(nrow(res_empty_n), 0L)

  empty_sup <- support[0L, ]
  testthat::expect_warning(
    res_empty_sup <- whep::check_crop_area_coverage(
      dplyr::filter(n_inputs, .data$item_cbs_code == 2511L),
      empty_sup
    ),
    class = "whep_crop_area_zero_with_n"
  )
  testthat::expect_equal(nrow(res_empty_sup), 1L)
  testthat::expect_equal(res_empty_sup$n_input_t, 150)

  # Legacy area_code inputs and reporting_polity_code-only inputs resolve cleanly.
  n_leg <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~year, ~n_input_t,
    10L,        2511L,          2010L, 100,
    10L,        2513L,          2010L, 40
  )
  sup_leg <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~year, ~land_use,  ~area_ha,
    10L,        2511L,          2010L, "cropland", 750
  )
  w_leg <- testthat::expect_warning(
    d_leg <- whep::check_crop_area_coverage(n_leg, sup_leg),
    class = "whep_crop_area_zero_with_n"
  )
  testthat::expect_identical(w_leg$affected_items, 2513L)
  testthat::expect_identical(d_leg$polity_code, "AUS-1901-2025")

  n_rep <- dplyr::rename(n_inputs, reporting_polity_code = "polity_code")
  sup_rep <- dplyr::rename(support, reporting_polity_code = "polity_code")
  testthat::expect_no_warning(
    whep::check_crop_area_coverage(n_rep, sup_rep, tol = 1e-6)
  )

  # Missing-column and bad-argument failure branches abort cleanly.
  testthat::expect_error(
    whep::check_crop_area_coverage(
      dplyr::select(n_inputs, -"n_input_t"),
      support
    ),
    "n_input_t"
  )
  testthat::expect_error(
    whep::check_crop_area_coverage(
      n_inputs,
      dplyr::select(support, -"area_ha")
    ),
    "area_ha"
  )
  testthat::expect_error(
    whep::check_crop_area_coverage(n_inputs, sup_prod),
    class = "whep_incompatible_item_key"
  )
  testthat::expect_error(
    whep::check_crop_area_coverage("not_a_df", support),
    "data frame"
  )
  testthat::expect_error(
    whep::check_crop_area_coverage(n_inputs, "not_a_df"),
    "data frame"
  )
  testthat::expect_error(
    whep::check_crop_area_coverage(
      dplyr::select(n_inputs, -"polity_code"),
      support
    ),
    class = "whep_missing_polity_key"
  )
  testthat::expect_error(
    whep::check_crop_area_coverage(
      dplyr::select(n_inputs, -"item_cbs_code"),
      support
    ),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    whep::check_crop_area_coverage(n_inputs, support, tol = -1),
    "tol"
  )
})


testthat::test_that("check_crop_area_coverage fast path handles mixed-case land_use, prod-to-cbs, and restricted access", {
  n_in <- whep::whep_carry_access(
    tibble::tribble(
      ~polity_code,    ~item_cbs_code, ~year, ~land_use,   ~n_input_t, ~data_access,
      "AUS-1901-2025", 2511L,          2010L, "Cropland",  100,        "restricted",
      "AUS-1901-2025", 2513L,          2010L, "CROPLAND",  50,         "restricted",
      "AUS-1901-2025", 2513L,          2010L, "GRASSLAND", 999,        "restricted",
      "AUS-1901-2025", 2514L,          2010L, NA_character_, 25,       "restricted"
    )
  )
  land <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~year, ~land_use,   ~area_ha,
    "AUS-1901-2025", 2511L,          2010L, "CROPLAND",  500,
    "AUS-1901-2025", 2513L,          2010L, "Grassland", 400
  )
  testthat::expect_warning(
    unc <- whep::check_crop_area_coverage(n_in, land),
    class = "whep_crop_area_zero_with_n"
  )
  testthat::expect_identical(unc$item_cbs_code, c(2513L, 2514L))
  testthat::expect_equal(unc$n_input_t, c(50, 25), tolerance = 1e-12)
  testthat::expect_identical(whep::whep_data_access(unc), "restricted")

  # .als_finalise deduplicating fallback vs unique fast path + restricted access
  crop_r <- whep::whep_carry_access(
    tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~land_use,  ~area_ha, ~data_access,
      0.25, 40.25, "AUS-1901-2025", 2511L,          2010L, "cropland", 100,      "restricted",
      0.25, 40.25, "AUS-1901-2025", 2511L,          2010L, "cropland", 50,       "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  grass <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~land_use,   ~area_ha,
    0.25, 40.25, "AUS-1901-2025", 3000L,          2010L, "grassland", 200
  )
  fin <- whep:::.als_finalise(crop_r, grass)
  testthat::expect_equal(fin$area_ha, c(150, 200), tolerance = 1e-12)
  testthat::expect_identical(whep::whep_data_access(fin), "restricted")
})

# ---- Offline invariants and edge cases -------------------------------------

testthat::test_that("ag_land_support conserves physical cropland/grassland partitions across fallback and multi-prod CBS pooling", {
  # Multi-year, multi-polity fixture adding:
  # - an unplaced crop (56 = maize -> CBS 2514) allocated via fallback weights
  # - two production items (89, 92) pooling into one CBS item (2520)
  data <- .alsf_data()
  data$type_cropland <- dplyr::bind_rows(
    data$type_cropland,
    dplyr::mutate(
      data$type_cropland,
      year = 2011L,
      type_ha = .data$type_ha * 1.2
    )
  )
  data$gridded_pasture <- dplyr::bind_rows(
    data$gridded_pasture,
    dplyr::mutate(
      data$gridded_pasture,
      year = 2011L,
      pasture_ha = .data$pasture_ha * 1.1
    )
  )
  extra_weights <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~crop_area_ha, ~area_weight,
    0.25, 50.25, "AUS-1901-2025", 89L,             100,           1,
    0.25, 50.25, "AUS-1901-2025", 92L,             200,           1
  ) |>
    tidyr::expand_grid(year = c(2010L, 2011L))
  data$crop_allocation$weights <- dplyr::bind_rows(
    data$crop_allocation$weights,
    extra_weights
  )
  extra_harv <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~faostat_area_ha,
    "AUS-1901-2025", 56L,             500,
    "AUS-1901-2025", 89L,             100,
    "AUS-1901-2025", 92L,             200
  ) |>
    tidyr::expand_grid(year = c(2010L, 2011L))
  data$harvested_area <- dplyr::bind_rows(data$harvested_area, extra_harv)

  out1 <- whep::build_ag_land_support(data = data)
  out2 <- whep::build_ag_land_support(data = data)
  # Strict idempotency including attributes.
  testthat::expect_identical(out1, out2)

  # Strict positivity and finiteness of every emitted area_ha.
  testthat::expect_true(all(is.finite(out1$area_ha) & out1$area_ha > 0))

  # Key uniqueness: one row per (lon, lat, polity_code, item_cbs_code, year, land_use).
  keys <- out1[, c(
    "lon",
    "lat",
    "polity_code",
    "item_cbs_code",
    "year",
    "land_use"
  )]
  testthat::expect_equal(nrow(dplyr::distinct(keys)), nrow(out1))

  # Fallback-placed maize (CBS 2514) appears on both AUS cells in both years.
  maize_rows <- dplyr::filter(
    out1,
    .data$polity_code == "AUS-1901-2025",
    .data$item_cbs_code == 2514L
  )
  testthat::expect_equal(nrow(maize_rows), 4L)

  # Multi-prod items (89 + 92) pool into a single CBS 2520 row per cell-year.
  pooled_2520 <- dplyr::filter(
    out1,
    .data$polity_code == "AUS-1901-2025",
    .data$item_cbs_code == 2520L
  )
  testthat::expect_equal(nrow(pooled_2520), 2L)

  # Physical cropland conservation per (lon, lat, year): exact match to
  # sum(type_ha) * sum(polity_frac).
  cell_frac <- data$cell_polity |>
    dplyr::summarise(frac_sum = sum(.data$polity_frac), .by = c("lon", "lat"))
  exp_crop <- data$type_cropland |>
    dplyr::summarise(
      phys_ha = sum(.data$type_ha),
      .by = c("lon", "lat", "year")
    ) |>
    dplyr::inner_join(cell_frac, by = c("lon", "lat")) |>
    dplyr::mutate(expected_ha = .data$phys_ha * .data$frac_sum)
  got_crop <- dplyr::filter(out1, .data$land_use == "cropland") |>
    dplyr::summarise(got_ha = sum(.data$area_ha), .by = c("lon", "lat", "year"))
  cmp_crop <- dplyr::inner_join(
    exp_crop,
    got_crop,
    by = c("lon", "lat", "year")
  )
  testthat::expect_equal(nrow(cmp_crop), 4L)
  testthat::expect_equal(
    cmp_crop$got_ha,
    cmp_crop$expected_ha,
    tolerance = 1e-12
  )

  # Physical grassland conservation per (lon, lat, year): exact match to
  # (pasture_ha + rangeland_ha) * sum(polity_frac).
  exp_grass <- data$gridded_pasture |>
    dplyr::mutate(phys_ha = .data$pasture_ha + .data$rangeland_ha) |>
    dplyr::inner_join(cell_frac, by = c("lon", "lat")) |>
    dplyr::mutate(expected_ha = .data$phys_ha * .data$frac_sum)
  got_grass <- dplyr::filter(out1, .data$land_use == "grassland") |>
    dplyr::summarise(got_ha = sum(.data$area_ha), .by = c("lon", "lat", "year"))
  cmp_grass <- dplyr::inner_join(
    exp_grass,
    got_grass,
    by = c("lon", "lat", "year")
  )
  testthat::expect_equal(nrow(cmp_grass), 4L)
  testthat::expect_equal(
    cmp_grass$got_ha,
    cmp_grass$expected_ha,
    tolerance = 1e-12
  )
})

testthat::test_that("build_ag_land_support edge cases: empty years, zero/NA/Inf filters, single-row, example validity, and abort guards", {
  base <- .alsf_data()

  # 1. years = integer(0) returns typed 0-row schema with empty held_years.
  empty_yrs <- whep::build_ag_land_support(years = integer(0), data = base)
  testthat::expect_s3_class(empty_yrs, "tbl_df")
  testthat::expect_equal(nrow(empty_yrs), 0L)
  testthat::expect_identical(attr(empty_yrs, "held_years"), integer(0L))
  testthat::expect_true(all(
    c(
      "year",
      "polity_code",
      "lon",
      "lat",
      "item_cbs_code",
      "land_use",
      "area_ha",
      "surface_source"
    ) %in%
      names(empty_yrs)
  ))

  # 2. Zero/negative/NA cells in type_cropland and zero-area gridded_pasture
  # are dropped cleanly while valid cells stay intact.
  dirty <- base
  dirty$type_cropland <- dplyr::bind_rows(
    dirty$type_cropland,
    tibble::tribble(
      ~lon, ~lat,  ~year, ~luh2_type, ~type_ha,
      5.25, 50.25, 2010L, "c3ann",    0,
      6.25, 50.25, 2010L, "c3ann",    -50,
      7.25, 50.25, 2010L, "c3ann",    NA_real_
    )
  )
  dirty$gridded_pasture$pasture_ha[2L] <- 0
  dirty$gridded_pasture$rangeland_ha[2L] <- 0
  dirty$harvested_area <- dplyr::bind_rows(
    dirty$harvested_area,
    tibble::tribble(
      ~polity_code,    ~item_prod_code, ~faostat_area_ha, ~year,
      "AUS-1901-2025", 56L,             0,                2010L,
      "AUS-1901-2025", 75L,             -10,              2010L,
      "AUS-1901-2025", 79L,             NA_real_,         2010L,
      "AUS-1901-2025", 83L,             Inf,              2010L
    )
  )
  out_dirty <- whep::build_ag_land_support(data = dirty)
  testthat::expect_true(all(
    is.finite(out_dirty$area_ha) & out_dirty$area_ha > 0
  ))
  testthat::expect_equal(
    sum(out_dirty$area_ha[out_dirty$land_use == "cropland"]),
    1500
  )
  testthat::expect_equal(
    sum(out_dirty$area_ha[out_dirty$land_use == "grassland"]),
    1000
  )

  # 3. Single-cell, single-polity, single-year across all grassland modes.
  single <- list(
    cell_polity = .alsf_cell_polity()[1L, ],
    type_cropland = .alsf_type_cropland()[1L, ],
    crop_allocation = list(
      weights = dplyr::filter(
        .alsf_allocation(2010L)$weights,
        .data$lon == 0.25,
        .data$item_prod_code == 15L
      ) |>
        dplyr::mutate(area_weight = 1),
      fallback = dplyr::filter(
        .alsf_allocation(2010L)$fallback,
        .data$lon == 0.25
      ) |>
        dplyr::mutate(cropland_weight = 1)
    ),
    harvested_area = dplyr::filter(
      .alsf_harvested_area(2010L),
      .data$polity_code == "AUS-1901-2025",
      .data$item_prod_code == 15L
    ),
    gridded_pasture = .alsf_gridded_pasture()[1L, ],
    states = .alsf_states()[1L, ]
  )
  for (gmode in c("gridded_pasture", "luh2", "none")) {
    out_s <- whep::build_ag_land_support(grassland = gmode, data = single)
    testthat::expect_equal(
      sum(out_s$area_ha[out_s$land_use == "cropland"]),
      600
    )
    if (identical(gmode, "none")) {
      testthat::expect_equal(nrow(out_s), 1L)
    } else {
      testthat::expect_equal(nrow(out_s), 2L)
    }
  }

  # 4. example = TRUE preserves whep_surface_source across polity_validity modes.
  ex_flag <- whep::build_ag_land_support(
    example = TRUE,
    polity_validity = "flag"
  )
  testthat::expect_true("reporting_polity_out_of_span" %in% names(ex_flag))
  testthat::expect_true(all(!ex_flag$reporting_polity_out_of_span))
  testthat::expect_named(
    attr(ex_flag, "whep_surface_source"),
    c("type_cropland", "crop_allocation", "grassland")
  )
  ex_drop <- whep::build_ag_land_support(
    example = TRUE,
    polity_validity = "drop"
  )
  testthat::expect_equal(nrow(ex_drop), 7L)

  # 5. Argument and missing-column abort guards.
  testthat::expect_error(
    whep::build_ag_land_support(grassland = "invalid", data = base),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_ag_land_support(polity_validity = "invalid", data = base),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_ag_land_support(beyond_horizon = "invalid", data = base),
    class = "rlang_error"
  )
  bad_pat <- base
  bad_pat$crop_patterns <- tibble::tibble(lon = 0.25, lat = 50.25)
  testthat::expect_error(whep::build_ag_land_support(data = bad_pat))

  bad_tc <- base
  bad_tc$type_cropland <- dplyr::select(bad_tc$type_cropland, -"type_ha")
  testthat::expect_error(whep::build_ag_land_support(data = bad_tc), "type_ha")

  bad_gp <- base
  bad_gp$gridded_pasture <- dplyr::select(
    bad_gp$gridded_pasture,
    -"rangeland_ha"
  )
  testthat::expect_error(
    whep::build_ag_land_support(data = bad_gp),
    "rangeland_ha"
  )

  bad_ha <- base
  bad_ha$harvested_area <- dplyr::select(
    bad_ha$harvested_area,
    -"faostat_area_ha"
  )
  testthat::expect_error(
    whep::build_ag_land_support(data = bad_ha),
    "faostat_area_ha"
  )

  bad_gh <- base
  bad_gh$grassland_ha <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AUS-1901-2025",
    year = 2010L
  )
  testthat::expect_error(whep::build_ag_land_support(data = bad_gh), "area_ha")
})

testthat::test_that("build_ag_land_support handles data.table inputs and propagates attribute-only restricted provenance from every non-empty input", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  base <- .alsf_data()
  ref <- whep::build_ag_land_support(data = base)

  # All inputs as data.table match tibble output identically with no leaks.
  dt_data <- lapply(base, function(x) {
    if (is.data.frame(x)) {
      data.table::as.data.table(x)
    } else {
      lapply(x, data.table::as.data.table)
    }
  })
  out_dt <- whep::build_ag_land_support(data = dt_data)
  testthat::expect_s3_class(out_dt, "tbl_df")
  testthat::expect_false(inherits(out_dt, "data.table"))
  testthat::expect_null(attr(out_dt, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(out_dt, ref)

  # Attribute-only restricted provenance propagates from each non-empty input.
  for (field in c(
    "cell_polity",
    "type_cropland",
    "harvested_area",
    "gridded_pasture"
  )) {
    d <- base
    d[[field]] <- mark_res(d[[field]])
    out <- whep::build_ag_land_support(data = d)
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
    testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))
  }
  d_w <- base
  d_w$crop_allocation$weights <- mark_res(d_w$crop_allocation$weights)
  testthat::expect_identical(
    whep::whep_data_access(whep::build_ag_land_support(data = d_w)),
    "restricted"
  )
  d_f <- base
  d_f$crop_allocation$fallback <- mark_res(d_f$crop_allocation$fallback)
  testthat::expect_identical(
    whep::whep_data_access(whep::build_ag_land_support(data = d_f)),
    "restricted"
  )
  d_st <- base
  d_st$states <- mark_res(d_st$states)
  testthat::expect_identical(
    whep::whep_data_access(
      whep::build_ag_land_support(grassland = "luh2", data = d_st)
    ),
    "restricted"
  )
  d_gh <- base
  d_gh$grassland_ha <- mark_res(tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AUS-1901-2025",
    year = 2010L,
    area_ha = 500
  ))
  testthat::expect_identical(
    whep::whep_data_access(whep::build_ag_land_support(data = d_gh)),
    "restricted"
  )
  d_pp <- base
  d_pp$harvested_area <- NULL
  d_pp$primary_prod <- mark_res(tibble::tribble(
    ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit, ~year, ~value,
    "AUS-1901-2025", "15",            2511L,          NA_character_,   "ha",  2010L, 1200,
    "AUS-1901-2025", "44",            2513L,          NA_character_,   "ha",  2010L, 300,
    "BWA-1966-2025", "15",            2511L,          NA_character_,   "ha",  2010L, 100
  ))
  testthat::expect_identical(
    whep::whep_data_access(whep::build_ag_land_support(data = d_pp)),
    "restricted"
  )

  # Restricted data.table cell_polity preserves restricted access without leak.
  cp_dt <- data.table::as.data.table(base$cell_polity) |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()
  cp_dt[, data_access := NULL]
  d_dt_r <- base
  d_dt_r$cell_polity <- cp_dt
  out_dt_r <- whep::build_ag_land_support(data = d_dt_r)
  testthat::expect_identical(whep::whep_data_access(out_dt_r), "restricted")
  testthat::expect_false(inherits(out_dt_r, "data.table"))
  testthat::expect_null(attr(out_dt_r, ".internal.selfref", exact = TRUE))
})

testthat::test_that("build_ag_land_support falls back to mocked default readers offline", {
  calls <- new.env(parent = emptyenv())
  calls$cp <- 0L
  calls$pp <- 0L
  mock_pp <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~unit, ~year, ~value,
    "AUS-1901-2025", "15",            2511L,          NA_character_,   "ha",  2010L, 1200,
    "AUS-1901-2025", "44",            2513L,          NA_character_,   "ha",  2010L, 300,
    "BWA-1966-2025", "15",            2511L,          NA_character_,   "ha",  2010L, 100,
    "AUS-1901-2025", "3000",          3000L,          NA_character_,   "ha",  2010L, 9999
  )
  testthat::local_mocked_bindings(
    build_cell_polity = function(...) {
      calls$cp <- calls$cp + 1L
      .alsf_cell_polity()
    },
    get_primary_production = function(years = NULL, ...) {
      calls$pp <- calls$pp + 1L
      mock_pp
    },
    .package = "whep"
  )
  d <- list(
    type_cropland = .alsf_type_cropland(),
    crop_allocation = .alsf_allocation(),
    gridded_pasture = .alsf_gridded_pasture()
  )
  out_mock <- whep::build_ag_land_support(years = 2010L, data = d)
  out_ref <- whep::build_ag_land_support(years = 2010L, data = .alsf_data())
  testthat::expect_identical(calls$cp, 1L)
  testthat::expect_identical(calls$pp, 1L)
  testthat::expect_identical(out_mock, out_ref)
})

testthat::test_that("check_crop_area_coverage handles data.table, negative area_ha, grass codes, abort metadata, and bad tol/action", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  n_dt <- data.table::data.table(
    polity_code = c(
      "AUS-1901-2025",
      "AUS-1901-2025",
      "AUS-1901-2025",
      "AUS-1901-2025",
      "AUS-1901-2025"
    ),
    item_cbs_code = c(2511L, 2513L, 3002L, 3003L, 2514L),
    year = 2010L,
    n_input_t = c(100, 40, 999, 888, -5)
  )
  sup_dt <- data.table::data.table(
    polity_code = c("AUS-1901-2025", "AUS-1901-2025"),
    item_cbs_code = c(2511L, 2513L),
    year = 2010L,
    land_use = c("cropland", "cropland"),
    area_ha = c(500, -10)
  )

  # Negative area_ha is caught as uncovered; 3002/3003 grass and negative N are ignored.
  w <- testthat::expect_warning(
    out <- whep::check_crop_area_coverage(n_dt, sup_dt),
    class = "whep_crop_area_zero_with_n"
  )
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_false(inherits(out, "data.table"))
  testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(out$item_cbs_code, 2513L)
  testthat::expect_equal(out$area_ha, -10)

  # action = "abort" attaches structured fields on the error condition.
  err <- testthat::expect_error(
    whep::check_crop_area_coverage(n_dt, sup_dt, action = "abort"),
    class = "whep_crop_area_zero_with_n"
  )
  testthat::expect_identical(err$affected_items, 2513L)
  testthat::expect_identical(err$n_keys, 1L)
  testthat::expect_equal(err$n_input_t, 40)

  # Restricted provenance propagates from ag_land_support alone on covered runs.
  n_ok <- tibble::tibble(
    polity_code = "AUS-1901-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    n_input_t = 100
  )
  sup_res <- mark_res(tibble::tibble(
    polity_code = "AUS-1901-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    land_use = "cropland",
    area_ha = 500
  ))
  clean <- testthat::expect_no_warning(
    whep::check_crop_area_coverage(n_ok, sup_res)
  )
  testthat::expect_equal(nrow(clean), 0L)
  testthat::expect_identical(whep::whep_data_access(clean), "restricted")

  # Invalid tol, action, and missing columns abort cleanly.
  for (bad_tol in list(NA_real_, Inf, c(0, 1), "0")) {
    testthat::expect_error(
      whep::check_crop_area_coverage(n_ok, sup_res, tol = bad_tol),
      "tol"
    )
  }
  testthat::expect_error(
    whep::check_crop_area_coverage(n_ok, sup_res, action = "bad"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::check_crop_area_coverage(
      n_ok,
      dplyr::select(sup_res, -"item_cbs_code")
    ),
    class = "whep_missing_column"
  )
  testthat::expect_error(
    whep::check_crop_area_coverage(dplyr::select(n_ok, -"year"), sup_res),
    "year"
  )
  testthat::expect_error(
    whep::check_crop_area_coverage(
      n_ok,
      dplyr::select(sup_res, -"polity_code")
    ),
    class = "whep_missing_polity_key"
  )
})

# ---- Mechanical bug regressions (W672 bugs 7-12) ---------------------------

testthat::test_that("check_crop_area_coverage preserves restricted provenance when nrow(crop_n) == 0", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  sup <- tibble::tibble(
    polity_code = "AUS-1901-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    land_use = "cropland",
    area_ha = 500
  )
  n_grass <- mark_res(tibble::tibble(
    polity_code = "AUS-1901-2025",
    item_cbs_code = 3000L,
    year = 2010L,
    n_input_t = 100
  ))
  res_grass <- testthat::expect_no_warning(
    whep::check_crop_area_coverage(n_grass, sup)
  )
  testthat::expect_equal(nrow(res_grass), 0L)
  testthat::expect_identical(whep::whep_data_access(res_grass), "restricted")

  # Restricted provenance also propagates from ag_land_support on empty n_inputs.
  n_empty <- tibble::tibble(
    polity_code = character(),
    item_cbs_code = integer(),
    year = integer(),
    n_input_t = double()
  )
  res_sup <- testthat::expect_no_warning(
    whep::check_crop_area_coverage(n_empty, mark_res(sup))
  )
  testthat::expect_equal(nrow(res_sup), 0L)
  testthat::expect_identical(whep::whep_data_access(res_sup), "restricted")
})

testthat::test_that("build_ag_land_support preserves restricted provenance on 0-row type_cropland and grassland_ha", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  base <- .alsf_data()

  gh0 <- mark_res(tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AUS-1901-2025",
    year = 2010L,
    area_ha = 500
  ))[0L, , drop = FALSE]
  d_gh0 <- base
  d_gh0$grassland_ha <- gh0
  out_gh0 <- whep::build_ag_land_support(data = d_gh0)
  testthat::expect_identical(whep::whep_data_access(out_gh0), "restricted")

  tc0 <- mark_res(base$type_cropland)[0L, , drop = FALSE]
  d_tc0 <- base
  d_tc0$type_cropland <- tc0
  out_tc0 <- whep::build_ag_land_support(
    years = 2010L,
    grassland = "none",
    data = d_tc0
  )
  testthat::expect_equal(nrow(out_tc0), 0L)
  testthat::expect_identical(whep::whep_data_access(out_tc0), "restricted")

  # Non-empty restricted type_cropland filtered to 0 rows by years keeps access.
  d_tc_miss <- base
  d_tc_miss$type_cropland <- mark_res(base$type_cropland)
  out_tc_miss <- whep::build_ag_land_support(
    years = 1995L,
    grassland = "none",
    data = d_tc_miss
  )
  testthat::expect_equal(nrow(out_tc_miss), 0L)
  testthat::expect_identical(whep::whep_data_access(out_tc_miss), "restricted")
})

testthat::test_that("explicitly requested years preserve grassland when cropland is empty", {
  base <- .alsf_data()
  d_empty_crop <- base
  d_empty_crop$type_cropland <- base$type_cropland[0L, , drop = FALSE]
  out_gp <- whep::build_ag_land_support(years = 2010L, data = d_empty_crop)
  testthat::expect_gt(nrow(out_gp), 0L)
  testthat::expect_setequal(out_gp$land_use, "grassland")
  testthat::expect_setequal(out_gp$year, 2010L)
  testthat::expect_equal(sum(out_gp$area_ha), 2000, tolerance = 1e-12)

  out_luh2 <- whep::build_ag_land_support(
    years = 2010L,
    grassland = "luh2",
    data = d_empty_crop
  )
  testthat::expect_gt(nrow(out_luh2), 0L)
  testthat::expect_setequal(out_luh2$land_use, "grassland")
  testthat::expect_equal(
    sum(out_luh2$area_ha),
    0.03 * whep:::.cell_area_ha_lat(50.25),
    tolerance = 1e-8
  )
})

testthat::test_that("grassland year-gap warning fires when a year has only zero, negative, or NA grassland rows", {
  base <- .alsf_data()
  base$type_cropland <- dplyr::bind_rows(
    base$type_cropland,
    tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      year = 2011L,
      luh2_type = "c3ann",
      type_ha = 500
    )
  )
  for (bad_val in list(0, -10, NA_real_)) {
    d <- base
    d$grassland_ha <- tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~year, ~area_ha,
      0.25, 50.25, "AUS-1901-2025", 2010L, 500,
      0.25, 50.25, "AUS-1901-2025", 2011L, bad_val
    )
    testthat::expect_warning(
      out <- whep::build_ag_land_support(data = d),
      "2011"
    )
    grass_yrs <- unique(out$year[out$land_use == "grassland"])
    testthat::expect_identical(grass_yrs, 2010L)
  }
})

testthat::test_that(".als_type_cropland filters negative and non-finite type_ha before cell summation", {
  for (bad_val in c(-100, Inf, -Inf)) {
    d <- .alsf_data()
    d$type_cropland$type_ha[2L] <- bad_val
    out <- whep::build_ag_land_support(grassland = "none", data = d)
    cell_one <- dplyr::filter(
      out,
      .data$lon == 0.25,
      .data$land_use == "cropland"
    )
    testthat::expect_equal(sum(cell_one$area_ha), 600, tolerance = 1e-12)
    testthat::expect_equal(sum(out$area_ha), 1100, tolerance = 1e-12)
  }
})

testthat::test_that(".als_read_gridded_pasture aborts on NA, non-finite, or negative pasture or rangeland", {
  cases <- list(
    list(col = "rangeland_ha", val = NA_real_),
    list(col = "pasture_ha", val = NA_real_),
    list(col = "pasture_ha", val = -10),
    list(col = "rangeland_ha", val = Inf)
  )
  for (cs in cases) {
    d <- .alsf_data()
    d$gridded_pasture[[cs$col]][1L] <- cs$val
    testthat::expect_error(
      whep::build_ag_land_support(data = d),
      class = "whep_error_ag_land_input"
    )
  }
})

testthat::test_that(".als_native_out_of_span uses half-open end_year matching .grass_polity_validity", {
  # Closed/succeeded polities treat end_year as exclusive:
  # F51-1947-1993 in 1993 and ANT-1961-2010 in 2010 are out of span.
  # Open-ended polities (AZE-1991-2025) stay valid at end_year (2025) and
  # go out of span at 2026. Unknown codes and NA years return FALSE.
  tbl <- tibble::tribble(
    ~polity_code,    ~year,
    "F51-1947-1993", 1946L,
    "F51-1947-1993", 1947L,
    "F51-1947-1993", 1992L,
    "F51-1947-1993", 1993L,
    "F51-1947-1993", 1994L,
    "ANT-1961-2010", 1960L,
    "ANT-1961-2010", 1961L,
    "ANT-1961-2010", 2009L,
    "ANT-1961-2010", 2010L,
    "AZE-1991-2025", 1990L,
    "AZE-1991-2025", 1991L,
    "AZE-1991-2025", 2025L,
    "AZE-1991-2025", 2026L,
    "ZZZ-9999-9999", 1993L,
    "F51-1947-1993", NA_integer_
  )
  expected <- c(
    TRUE,
    FALSE,
    FALSE,
    TRUE,
    TRUE,
    TRUE,
    FALSE,
    FALSE,
    TRUE,
    TRUE,
    FALSE,
    FALSE,
    TRUE,
    FALSE,
    FALSE
  )
  testthat::expect_identical(whep:::.als_native_out_of_span(tbl), expected)

  # Exact parity with .grass_polity_validity() on every finite-year row.
  fin_tbl <- tbl[!is.na(tbl$year), ]
  grass_flagged <- suppressWarnings(
    whep:::.grass_polity_validity(fin_tbl, "flag")
  )
  testthat::expect_identical(
    whep:::.als_native_out_of_span(fin_tbl),
    grass_flagged$reporting_polity_out_of_span
  )

  # End-to-end build_ag_land_support() on F51-1947-1993 across 1992 (valid)
  # and 1993 (exclusive succession year, out of span).
  d <- list(
    cell_polity = tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~polity_frac,
      0.25, 50.25, "F51-1947-1993", 1
    ),
    type_cropland = tibble::tribble(
      ~lon, ~lat,  ~year, ~luh2_type, ~type_ha,
      0.25, 50.25, 1992L, "c3ann",    500,
      0.25, 50.25, 1993L, "c3ann",    500
    ),
    crop_allocation = list(
      weights = tibble::tribble(
        ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha, ~area_weight,
        0.25, 50.25, "F51-1947-1993", 15L,             1992L, 500,           1,
        0.25, 50.25, "F51-1947-1993", 15L,             1993L, 500,           1
      ),
      fallback = tibble::tribble(
        ~lon, ~lat,  ~polity_code,    ~year, ~cropland_weight,
        0.25, 50.25, "F51-1947-1993", 1992L, 1,
        0.25, 50.25, "F51-1947-1993", 1993L, 1
      )
    ),
    harvested_area = tibble::tribble(
      ~polity_code,    ~item_prod_code, ~year, ~faostat_area_ha,
      "F51-1947-1993", 15L,             1992L, 500,
      "F51-1947-1993", 15L,             1993L, 500
    )
  )
  testthat::expect_warning(
    kept <- whep::build_ag_land_support(grassland = "none", data = d),
    "F51-1947-1993"
  )
  testthat::expect_setequal(kept$year, c(1992L, 1993L))
  testthat::expect_warning(
    flagged <- whep::build_ag_land_support(
      grassland = "none",
      polity_validity = "flag",
      data = d
    ),
    "F51-1947-1993"
  )
  testthat::expect_identical(
    flagged$reporting_polity_out_of_span,
    flagged$year == 1993L
  )
  testthat::expect_warning(
    dropped <- whep::build_ag_land_support(
      grassland = "none",
      polity_validity = "drop",
      data = d
    ),
    "F51-1947-1993"
  )
  testthat::expect_identical(unique(dropped$year), 1992L)
})
