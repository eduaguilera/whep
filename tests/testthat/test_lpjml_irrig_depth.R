# Annual irrigation depth per cell, item and water regime. Offline
# throughout: the LPJmL cubes are injected or the readers mocked.

# Applied water per month as a share of the peak month: 12 peaks a year, so
# an annual depth is exactly 12 times the stand's `peak_mm`.
.lid_month_pattern <- function() {
  c(0, 0, 0, 0, 1, 2, 4, 3, 2, 0, 0, 0)
}

# Two cells. Cell A grows every crop the tests need, irrigated and rainfed;
# cell B only rainfed maize. Annual depths: maize 120, rice 600, rainfed
# (paddy) rice 240, others 360, temperate cereals 180, tropical cereals 60.
.lid_stands <- function() {
  tibble::tribble(
    ~lon, ~lat, ~band_name,                    ~stand_frac, ~peak_mm,
    0.25, 0.25, "irrigated maize",             0.2,         10,
    0.25, 0.25, "rainfed maize",               0.3,         0,
    0.25, 0.25, "irrigated rice",              0.1,         50,
    0.25, 0.25, "rainfed rice",                0.05,        20,
    0.25, 0.25, "irrigated others",            0.1,         30,
    0.25, 0.25, "rainfed others",              0.2,         0,
    0.25, 0.25, "irrigated temperate cereals", 0.05,        15,
    0.25, 0.25, "irrigated tropical cereals",  0.15,        5,
    0.75, 0.25, "rainfed maize",               0.5,         0
  )
}

# The run's 32-band vocabulary, as cftfrac.nc names and numbers it.
.lid_band_vocab <- function() {
  path <- system.file("extdata", "lpjml_cft_bands.csv", package = "whep")
  utils::read.csv(path, stringsAsFactors = FALSE) |>
    tibble::as_tibble() |>
    dplyr::filter(.data$output == "cftfrac") |>
    dplyr::select("band", "band_name")
}

# Every band appears at a third cell with no stand, so both cubes carry the
# full vocabulary as a run does; zero-area stands carry no water.
.lid_background <- function() {
  tidyr::expand_grid(
    lon = 10.25,
    lat = 10.25,
    .lid_band_vocab(),
    stand_frac = 0,
    peak_mm = 0
  )
}

.lid_cube_rows <- function(stands = .lid_stands(), year = 2010L) {
  dplyr::bind_rows(stands, .lid_background()) |>
    dplyr::select(-dplyr::any_of("band")) |>
    dplyr::left_join(.lid_band_vocab(), by = "band_name") |>
    dplyr::mutate(year = year)
}

.lid_airrig <- function(stands = .lid_stands(), year = 2010L) {
  .lid_cube_rows(stands, year) |>
    tidyr::expand_grid(month = 1:12) |>
    dplyr::mutate(
      value = .data$peak_mm * .lid_month_pattern()[.data$month]
    ) |>
    dplyr::select("lon", "lat", "year", "month", "band", "band_name", "value")
}

.lid_stand_frac <- function(stands = .lid_stands(), year = 2010L) {
  .lid_cube_rows(stands, year) |>
    dplyr::select(
      "lon",
      "lat",
      "year",
      "band",
      "band_name",
      value = "stand_frac"
    )
}

.lid_vintage <- function() {
  tibble::tibble(
    lpjml_version = "LPJmL C Version 6.1.1",
    lpjml_git_hash = "e6e6c42b88354f4a0df945e55f2ccf3c4a3cb605",
    lpjml_run = "fixture/scenario_1, started Mon Aug 31 14:13:10 2026"
  )
}

.lid_data <- function(stands = .lid_stands(), year = 2010L) {
  list(
    airrig_month = .lid_airrig(stands, year),
    stand_frac = .lid_stand_frac(stands, year),
    vintage = .lid_vintage()
  )
}

# WHEP's regime areas in cell A (polity 1): maize, rice, tomatoes ("others"),
# and Cereals, Other pooling buckwheat (temperate cereals) and fonio (tropical
# cereals); in cell B, irrigated maize where LPJmL has only a rainfed stand.
.lid_areas <- function(year = 2010L) {
  tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
    0.25, 0.25, "ARM-1991-2025", 56L,             30,          20,
    0.25, 0.25, "ARM-1991-2025", 27L,             5,           10,
    0.25, 0.25, "ARM-1991-2025", 388L,            0,           8,
    0.25, 0.25, "ARM-1991-2025", 89L,             0,           30,
    0.25, 0.25, "ARM-1991-2025", 94L,             0,           10,
    0.75, 0.25, "ARM-1991-2025", 56L,             50,          2
  ) |>
    dplyr::mutate(year = year)
}

.lid_row <- function(x, lon, cbs, regime = "irrigated") {
  x[
    x$lon == lon & x$item_cbs_code == cbs & x$water_regime == regime,
  ]
}

testthat::test_that("the twelve months sum to the annual depth per stand", {
  crop <- whep:::.lid_crop_depth(data = .lid_data())
  a <- crop[crop$lon == 0.25, ]
  depth <- stats::setNames(a$irrig_mm_irrigated, a$lpjml_crop)
  testthat::expect_equal(
    depth[c("maize", "rice", "others", "temperate cereals")],
    c(maize = 120, rice = 600, others = 360, "temperate cereals" = 180)
  )
  maize <- a[a$lpjml_crop == "maize", ]
  testthat::expect_equal(maize$stand_frac_irrigated, 0.2)
  testthat::expect_equal(maize$stand_frac_rainfed, 0.3)
  testthat::expect_equal(maize$irrig_mm_rainfed, 0)
  # Cell B has no irrigated maize stand: no depth, and not a zero one.
  b <- crop[crop$lon == 0.75, ]
  testthat::expect_identical(b$lpjml_crop, "maize")
  testthat::expect_true(is.na(b$irrig_mm_irrigated))
  # The zero-area background cell yields no row at all.
  testthat::expect_false(any(crop$lon == 10.25))
})

testthat::test_that("the crop grain keeps the paddy water on rainfed rice", {
  crop <- whep:::.lid_crop_depth(data = .lid_data())
  rice <- crop[crop$lon == 0.25 & crop$lpjml_crop == "rice", ]
  testthat::expect_equal(rice$irrig_mm_rainfed, 240)
  testthat::expect_equal(rice$irrig_mm_irrigated, 600)
})

testthat::test_that("every row carries the run's vintage", {
  out <- whep:::.lpjml_irrig_depth(.lid_areas(), data = .lid_data())
  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_vals_in_set(
    out,
    "lpjml_git_hash",
    "e6e6c42b88354f4a0df945e55f2ccf3c4a3cb605"
  )
  pointblank::expect_col_vals_not_null(out, "lpjml_version")
  pointblank::expect_col_vals_not_null(out, "lpjml_run")
})

testthat::test_that("items take their crop's depth; others is a proxy", {
  out <- whep:::.lpjml_irrig_depth(.lid_areas(), data = .lid_data())
  maize <- .lid_row(out, 0.25, 2514L)
  testthat::expect_equal(maize$irrig_mm, 120)
  testthat::expect_identical(maize$method_irrig_depth, "lpjml_airrig_stand")
  rice <- .lid_row(out, 0.25, 2807L)
  testthat::expect_equal(rice$irrig_mm, 600)
  # Tomatoes sit on LPJmL's composite "others" stand.
  tomatoes <- .lid_row(out, 0.25, 2601L)
  testthat::expect_equal(tomatoes$irrig_mm, 360)
  testthat::expect_identical(tomatoes$method_irrig_depth, "lpjml_others_proxy")
  testthat::expect_identical(tomatoes$lpjml_crop, "others")
})

testthat::test_that("an item pooling crops weights them by WHEP hectares", {
  out <- whep:::.lpjml_irrig_depth(.lid_areas(), data = .lid_data())
  # Cereals, Other: buckwheat (30 irrigated ha, temperate cereals 180 mm)
  # and fonio (10 ha, tropical cereals 60 mm). LPJmL's stands (0.05 and
  # 0.15) would weight them the other way round, giving 90 mm.
  cereals <- .lid_row(out, 0.25, 2520L)
  testthat::expect_equal(cereals$irrig_mm, (30 * 180 + 10 * 60) / 40)
  testthat::expect_identical(cereals$method_irrig_depth, "lpjml_airrig_stand")
  testthat::expect_identical(
    cereals$lpjml_crop,
    "temperate cereals+tropical cereals"
  )
  # Moving WHEP's hectares moves the depth; LPJmL's stand area does not.
  areas <- .lid_areas()
  areas$irrigated_ha[areas$item_prod_code == 89L] <- 10
  areas$irrigated_ha[areas$item_prod_code == 94L] <- 30
  swapped <- whep:::.lpjml_irrig_depth(areas, data = .lid_data())
  testthat::expect_equal(
    .lid_row(swapped, 0.25, 2520L)$irrig_mm,
    (10 * 180 + 30 * 60) / 40
  )
})

testthat::test_that("a depth under the recycled pre-1901 weather says so", {
  out <- whep:::.lpjml_irrig_depth(
    .lid_areas(1890L),
    data = .lid_data(year = 1890L)
  )
  testthat::expect_identical(
    .lid_row(out, 0.25, 2514L)$method_irrig_depth,
    "lpjml_airrig_stand_recycled_climate"
  )
  testthat::expect_identical(
    .lid_row(out, 0.25, 2601L)$method_irrig_depth,
    "lpjml_others_proxy_recycled_climate"
  )
  # Only LPJmL's own depths are stamped: a missing depth stays as it is.
  testthat::expect_identical(
    .lid_row(out, 0.75, 2514L)$method_irrig_depth,
    "no_irrigated_stand"
  )
  testthat::expect_identical(
    .lid_row(out, 0.25, 2514L, "rainfed")$method_irrig_depth,
    "rainfed_regime"
  )
})

testthat::test_that("rainfed rows are zero by definition, rice included", {
  out <- whep:::.lpjml_irrig_depth(.lid_areas(), data = .lid_data())
  rainfed <- out[out$water_regime == "rainfed", ]
  testthat::expect_true(all(rainfed$irrig_mm == 0))
  testthat::expect_true(all(rainfed$method_irrig_depth == "rainfed_regime"))
  # Rice's rainfed stand received 240 mm of paddy water, but the rainfed
  # regime is unirrigated by definition.
  testthat::expect_equal(.lid_row(out, 0.25, 2807L, "rainfed")$irrig_mm, 0)
  # Rows follow WHEP's hectares: a regime with none has no row.
  testthat::expect_identical(nrow(.lid_row(out, 0.25, 2601L, "rainfed")), 0L)
})

testthat::test_that("no irrigated stand in the cell means no depth, not 0", {
  out <- whep:::.lpjml_irrig_depth(.lid_areas(), data = .lid_data())
  maize_b <- .lid_row(out, 0.75, 2514L)
  testthat::expect_true(is.na(maize_b$irrig_mm))
  testthat::expect_identical(maize_b$method_irrig_depth, "no_irrigated_stand")
  testthat::expect_identical(maize_b$lpjml_crop, "maize")
})

testthat::test_that("an irrigated item with no LPJmL crop is stamped, not filled", {
  areas <- dplyr::bind_rows(
    .lid_areas(),
    tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      polity_code = "ARM-1991-2025",
      item_prod_code = 51L,
      rainfed_ha = 0,
      irrigated_ha = 3,
      year = 2010L
    )
  )
  out <- whep:::.lpjml_irrig_depth(areas, data = .lid_data())
  beer <- .lid_row(out, 0.25, 2656L)
  testthat::expect_true(is.na(beer$irrig_mm))
  testthat::expect_identical(beer$method_irrig_depth, "no_band")
})

testthat::test_that("regime areas with a missing hectare abort", {
  areas <- .lid_areas()
  areas$irrigated_ha[1] <- NA
  testthat::expect_error(
    whep:::.lpjml_irrig_depth(areas, data = .lid_data()),
    class = "whep_lpjml_irrig_depth_areas"
  )
})
testthat::test_that("depth x irrigated stand reproduces the irrigated water", {
  # The reference is build_crop_water_use() on the same cubes: its
  # airrig_cell_mm, summed over the irrigated bands and the months and times
  # the cell area, is the irrigated part of the cell's applied water.
  d <- .lid_data()
  cwu <- whep::build_crop_water_use(
    data = list(
      airrig_month = d$airrig_month,
      stand_frac = d$stand_frac,
      country_grid = tibble::tibble(
        lon = 0.25,
        lat = 0.25,
        polity_code = "ARM-1991-2025",
        cell_area_frac = 1
      )
    )
  )
  cell_area_ha <- whep:::.cell_area_ha_lat(0.25)
  reference <- cwu |>
    dplyr::filter(stringr::str_starts(.data$band_name, "irrigated")) |>
    dplyr::summarise(m3 = sum(.data$airrig_cell_mm) * cell_area_ha * 10) |>
    dplyr::pull("m3")
  crop <- whep:::.lid_crop_depth(data = d)
  crop_a <- crop[crop$lon == 0.25, ]
  from_depth <- sum(
    crop_a$irrig_mm_irrigated * crop_a$stand_frac_irrigated,
    na.rm = TRUE
  ) *
    cell_area_ha *
    10
  testthat::expect_gt(reference, 0)
  testthat::expect_equal(from_depth, reference)
  # Through the item mapping: every item carries its crop's depth unchanged,
  # so each crop's water is still depth x stand, whichever items share it.
  items <- whep:::.lid_item_depth(
    dplyr::filter(.lid_areas(), .data$lon == 0.25),
    crop_a
  )
  per_crop <- dplyr::distinct(
    items[is.finite(items$irrig_mm), ],
    .data$lpjml_crop,
    .data$irrig_mm,
    .data$stand_frac_irrigated
  )
  testthat::expect_identical(anyDuplicated(per_crop$lpjml_crop), 0L)
  testthat::expect_equal(
    sum(per_crop$irrig_mm * per_crop$stand_frac_irrigated) *
      cell_area_ha *
      10,
    reference
  )
})

testthat::test_that("a stand short of a month aborts where the gap is made", {
  d <- .lid_data()
  d$airrig_month <- d$airrig_month[
    !(d$airrig_month$band_name == "irrigated maize" &
      d$airrig_month$lon == 0.25 &
      d$airrig_month$month == 7L),
  ]
  # The cell-water identity holds over the eleven months that remain, so it
  # cannot see the absent July; the guard must.
  cwu <- whep::build_crop_water_use(
    data = list(
      airrig_month = d$airrig_month,
      stand_frac = d$stand_frac,
      country_grid = tibble::tibble(
        lon = 0.25,
        lat = 0.25,
        polity_code = "ARM-1991-2025",
        cell_area_frac = 1
      )
    )
  )
  expect_supplied_guard(
    identity = isTRUE(all.equal(
      sum(cwu$airrig_cell_mm),
      sum(cwu$airrig_stand_mm * cwu$stand_frac)
    )),
    guard = whep:::.lid_crop_depth(data = d),
    class = "whep_lpjml_irrig_depth_months"
  )
})

testthat::test_that("a stand with area and no water row aborts", {
  d <- .lid_data()
  d$airrig_month <- d$airrig_month[
    !(d$airrig_month$band_name == "irrigated rice" &
      d$airrig_month$lon == 0.25),
  ]
  testthat::expect_error(
    whep:::.lid_crop_depth(data = d),
    class = "whep_lpjml_irrig_depth_gap"
  )
})

testthat::test_that("a cube missing a crop band aborts", {
  d <- .lid_data()
  d$airrig_month <- d$airrig_month[
    d$airrig_month$band_name != "irrigated pulses",
  ]
  testthat::expect_error(
    whep:::.lid_crop_depth(data = d),
    class = "whep_lpjml_irrig_depth_bands"
  )
})

testthat::test_that("the single-band cube of the defective vintage aborts", {
  # The 2026-08-27 cube put every crop's water on one band.
  d <- .lid_data()
  d$airrig_month$value[d$airrig_month$band_name != "irrigated others"] <- 0
  testthat::expect_error(
    whep:::.lid_crop_depth(data = d),
    "single band"
  )
})

testthat::test_that("a run without cft_airrig_month aborts, never falls back", {
  run <- withr::local_tempdir()
  file.create(file.path(run, "cftfrac.nc"))
  testthat::expect_error(
    whep:::.lpjml_irrig_depth(.lid_areas(), run_dir = run),
    class = "whep_lpjml_irrig_depth_vintage"
  )
})

testthat::test_that("with no run and no published pin, the error names both", {
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  testthat::local_mocked_bindings(.lid_pin_registered = function() FALSE)
  testthat::expect_error(
    whep:::.lpjml_irrig_depth(.lid_areas()),
    class = "whep_lpjml_irrig_depth_no_pin"
  )
  testthat::expect_error(
    whep:::.lpjml_irrig_depth(.lid_areas()),
    "run_dir"
  )
})

testthat::test_that("the pin is read when published and no run is named", {
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  pinned <- whep:::.lid_crop_depth(data = .lid_data())
  testthat::local_mocked_bindings(
    .lid_pin_registered = function() TRUE,
    .read_lpjml_pin = function(alias, years = NULL) {
      testthat::expect_identical(alias, "lpjml-crop-irrig-depth")
      pinned
    }
  )
  out <- whep:::.lpjml_irrig_depth(.lid_areas())
  testthat::expect_equal(.lid_row(out, 0.25, 2514L)$irrig_mm, 120)
})

testthat::test_that("supplied cubes need the run they came from", {
  d <- .lid_data()
  d$vintage <- NULL
  testthat::expect_error(
    whep:::.lid_crop_depth(data = d),
    class = "whep_lpjml_irrig_depth_vintage"
  )
})

testthat::test_that("the vintage is read from both cubes, which must agree", {
  attrs <- list(
    source = "LPJmL C Version 6.1.1",
    GIT_hash = "e6e6c42b88354f4a0df945e55f2ccf3c4a3cb605",
    history = "Mon Aug 31 14:13:10 2026: ./bin/lpjml config.json"
  )
  testthat::local_mocked_bindings(.lid_file_attrs = function(path) attrs)
  run <- file.path("runs", "global_v2", "output", "scenario_1")
  vintage <- whep:::.lid_run_vintage(run)
  testthat::expect_identical(vintage$lpjml_version, "LPJmL C Version 6.1.1")
  testthat::expect_identical(
    vintage$lpjml_run,
    "global_v2/scenario_1, started Mon Aug 31 14:13:10 2026"
  )
  testthat::local_mocked_bindings(
    .lid_file_attrs = function(path) {
      if (basename(path) == "cftfrac.nc") {
        attrs$history <- "Thu Aug 27 09:00:00 2026: ./bin/lpjml config.json"
      }
      attrs
    }
  )
  testthat::expect_error(
    whep:::.lid_run_vintage(run),
    class = "whep_lpjml_irrig_depth_vintage"
  )
})

testthat::test_that("a table mixing two runs cannot be stamped", {
  crop <- whep:::.lid_crop_depth(data = .lid_data())
  crop$lpjml_run[1] <- "another run"
  testthat::expect_error(
    whep:::.lid_vintage_of(crop),
    class = "whep_lpjml_irrig_depth_vintage"
  )
})

testthat::test_that("every mapped item's basis is a known one", {
  bands <- whep:::.lid_item_bands()
  testthat::expect_setequal(
    unique(bands$method_irrig_depth),
    c("lpjml_airrig_stand", "lpjml_crop_proxy", "lpjml_others_proxy")
  )
  # Each item's crop is one LPJmL actually has a band for.
  testthat::expect_true(all(
    bands$lpjml_crop %in%
      whep:::.lrg_crop_bands(include_others = TRUE)$lpjml_crop
  ))
})

testthat::test_that(".lpjml_irrig_depth runs natively on polity_code", {
  areas_pol <- .lid_areas()
  testthat::expect_false("area_code" %in% names(areas_pol))

  out_pol <- whep:::.lpjml_irrig_depth(areas_pol, data = .lid_data())

  testthat::expect_true("polity_code" %in% names(out_pol))
  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_gt(nrow(out_pol), 0L)

  bad_empty <- dplyr::mutate(areas_pol, polity_code = "")
  testthat::expect_error(
    whep:::.lid_check_areas(bad_empty),
    class = "whep_lpjml_irrig_depth_areas"
  )
})

testthat::test_that(".lpjml_irrig_depth carries restricted access with zero selfref leak", {
  areas_res <- whep::whep_carry_access(
    dplyr::mutate(.lid_areas(), data_access = "restricted")
  )
  out <- whep:::.lpjml_irrig_depth(areas_res, data = .lid_data())

  testthat::expect_identical(whep::whep_data_access(out), "restricted")
  testthat::expect_null(attr(out, ".internal.selfref"))

  d <- .lid_data()
  d$airrig_month <- whep::whep_carry_access(
    dplyr::mutate(d$airrig_month, data_access = "restricted")
  )
  crop_res <- whep:::.lid_crop_depth(data = d)
  testthat::expect_identical(whep::whep_data_access(crop_res), "restricted")
  testthat::expect_null(attr(crop_res, ".internal.selfref"))
})

testthat::test_that(".lid_annual_depth rejects duplicate months within a 12-row stand", {
  d <- .lid_data()
  # Replace month 12 with a duplicate month 1 so n_rows == 12 but n_months == 11.
  idx_12 <- which(d$airrig_month$month == 12L)[[1L]]
  d$airrig_month$month[[idx_12]] <- 1L
  testthat::expect_error(
    whep:::.lid_crop_depth(data = d),
    class = "whep_lpjml_irrig_depth_months"
  )
})

testthat::test_that("multi-year filtering, exact 1900/1901 climate boundary, and lpjml_crop_proxy work end-to-end", {
  d_multi <- list(
    airrig_month = dplyr::bind_rows(
      .lid_airrig(year = 1900L),
      .lid_airrig(year = 1901L),
      .lid_airrig(year = 2010L)
    ),
    stand_frac = dplyr::bind_rows(
      .lid_stand_frac(year = 1900L),
      .lid_stand_frac(year = 1901L),
      .lid_stand_frac(year = 2010L)
    ),
    vintage = .lid_vintage()
  )
  # Include item 636L (Forage and silage, maize -> CBS 2000, lpjml_crop = "maize",
  # lpjml_basis = "proxy" -> method "lpjml_crop_proxy").
  fodder_row <- function(yr) {
    tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      polity_code = "ARM-1991-2025",
      item_prod_code = 636L,
      rainfed_ha = 4,
      irrigated_ha = 6,
      year = yr
    )
  }
  areas_multi <- dplyr::bind_rows(
    .lid_areas(1900L),
    fodder_row(1900L),
    .lid_areas(1901L),
    fodder_row(1901L),
    .lid_areas(2010L),
    fodder_row(2010L)
  )

  # Explicit years argument filters both areas and crop cubes.
  out <- whep:::.lpjml_irrig_depth(
    areas_multi,
    years = c(1900L, 1901L),
    data = d_multi
  )
  testthat::expect_setequal(unique(out$year), c(1900L, 1901L))

  # Exact 1900 vs 1901 boundary for all three LPJmL methods.
  out_1900 <- out[out$year == 1900L, ]
  out_1901 <- out[out$year == 1901L, ]
  testthat::expect_identical(
    .lid_row(out_1900, 0.25, 2514L)$method_irrig_depth,
    "lpjml_airrig_stand_recycled_climate"
  )
  testthat::expect_identical(
    .lid_row(out_1901, 0.25, 2514L)$method_irrig_depth,
    "lpjml_airrig_stand"
  )
  testthat::expect_identical(
    .lid_row(out_1900, 0.25, 2000L)$method_irrig_depth,
    "lpjml_crop_proxy_recycled_climate"
  )
  testthat::expect_identical(
    .lid_row(out_1901, 0.25, 2000L)$method_irrig_depth,
    "lpjml_crop_proxy"
  )
  testthat::expect_equal(.lid_row(out_1901, 0.25, 2000L)$irrig_mm, 120)
  testthat::expect_identical(
    .lid_row(out_1901, 0.25, 2000L)$lpjml_crop,
    "maize"
  )
  testthat::expect_identical(
    .lid_row(out_1900, 0.25, 2601L)$method_irrig_depth,
    "lpjml_others_proxy_recycled_climate"
  )
  testthat::expect_identical(
    .lid_row(out_1901, 0.25, 2601L)$method_irrig_depth,
    "lpjml_others_proxy"
  )

  # Stand-fill, missing-stand, and no-band methods never get recycled suffix.
  non_lpjml <- c(
    whep:::.lid_stand_fill_methods(),
    "no_irrigated_stand",
    "no_band"
  )
  stamped <- whep:::.lid_climate_stamp(
    non_lpjml,
    rep(1890L, length(non_lpjml))
  )
  testthat::expect_identical(stamped, non_lpjml)
})

testthat::test_that(".lid_cbs_depth enforces method-rank downgrades, NA propagation, and conservation bounds", {
  # Verify strict ordering of .lid_method_rank().
  ranks <- whep:::.lid_method_rank()
  testthat::expect_identical(
    ranks,
    c(
      whep:::.lid_lpjml_methods(),
      whep:::.lid_stand_fill_methods(),
      "no_irrigated_stand",
      "no_band"
    )
  )

  # Direct pooling tests across all combinations in one fixture:
  # - CBS 1001: two items sharing same crop ("maize") -> single crop name, exact depth
  # - CBS 1002: lpjml_airrig_stand + lpjml_crop_proxy -> downgrades to lpjml_crop_proxy
  # - CBS 1003: lpjml_airrig_stand + lpjml_others_proxy -> downgrades to lpjml_others_proxy
  # - CBS 1004: lpjml_airrig_stand + no_irrigated_stand -> NA depth & no_irrigated_stand
  # - CBS 1005: no_irrigated_stand + no_band -> NA depth & no_band
  # - CBS 1006: all no_band -> NA lpjml_crop, NA depth, no_band
  pooled_in <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~irrigated_ha, ~irrig_mm, ~lpjml_crop,         ~method_irrig_depth,
    0.25, 0.25, "ARM-1991-2025", 1001L,          2010L, 10,            120,       "maize",             "lpjml_airrig_stand",
    0.25, 0.25, "ARM-1991-2025", 1001L,          2010L, 30,            120,       "maize",             "lpjml_airrig_stand",
    0.25, 0.25, "ARM-1991-2025", 1002L,          2010L, 10,            120,       "maize",             "lpjml_airrig_stand",
    0.25, 0.25, "ARM-1991-2025", 1002L,          2010L, 30,            200,       "temperate cereals", "lpjml_crop_proxy",
    0.25, 0.25, "ARM-1991-2025", 1003L,          2010L, 20,            100,       "maize",             "lpjml_airrig_stand",
    0.25, 0.25, "ARM-1991-2025", 1003L,          2010L, 20,            300,       "others",            "lpjml_others_proxy",
    0.25, 0.25, "ARM-1991-2025", 1004L,          2010L, 90,            120,       "maize",             "lpjml_airrig_stand",
    0.25, 0.25, "ARM-1991-2025", 1004L,          2010L, 10,            NA_real_,  "rice",              "no_irrigated_stand",
    0.25, 0.25, "ARM-1991-2025", 1005L,          2010L, 10,            NA_real_,  "rice",              "no_irrigated_stand",
    0.25, 0.25, "ARM-1991-2025", 1005L,          2010L, 10,            NA_real_,  NA_character_,       "no_band",
    0.25, 0.25, "ARM-1991-2025", 1006L,          2010L, 5,             NA_real_,  NA_character_,       "no_band"
  )
  pooled <- whep:::.lid_cbs_depth(pooled_in)
  row_of <- function(code) pooled[pooled$item_cbs_code == code, ]

  testthat::expect_identical(row_of(1001L)$lpjml_crop, "maize")
  testthat::expect_equal(row_of(1001L)$irrig_mm, 120)
  testthat::expect_identical(
    row_of(1001L)$method_irrig_depth,
    "lpjml_airrig_stand"
  )

  testthat::expect_identical(
    row_of(1002L)$lpjml_crop,
    "maize+temperate cereals"
  )
  testthat::expect_equal(row_of(1002L)$irrig_mm, (10 * 120 + 30 * 200) / 40)
  testthat::expect_identical(
    row_of(1002L)$method_irrig_depth,
    "lpjml_crop_proxy"
  )
  testthat::expect_gte(row_of(1002L)$irrig_mm, 120)
  testthat::expect_lte(row_of(1002L)$irrig_mm, 200)

  testthat::expect_identical(row_of(1003L)$lpjml_crop, "maize+others")
  testthat::expect_equal(row_of(1003L)$irrig_mm, 200)
  testthat::expect_identical(
    row_of(1003L)$method_irrig_depth,
    "lpjml_others_proxy"
  )

  testthat::expect_true(is.na(row_of(1004L)$irrig_mm))
  testthat::expect_identical(
    row_of(1004L)$method_irrig_depth,
    "no_irrigated_stand"
  )

  testthat::expect_true(is.na(row_of(1005L)$irrig_mm))
  testthat::expect_identical(row_of(1005L)$method_irrig_depth, "no_band")
  testthat::expect_identical(row_of(1005L)$lpjml_crop, "rice")

  testthat::expect_true(is.na(row_of(1006L)$irrig_mm))
  testthat::expect_true(is.na(row_of(1006L)$lpjml_crop))
  testthat::expect_identical(row_of(1006L)$method_irrig_depth, "no_band")

  # All finite depths produced by .lpjml_irrig_depth() are non-negative.
  full <- whep:::.lpjml_irrig_depth(.lid_areas(), data = .lid_data())
  fin_mm <- full$irrig_mm[is.finite(full$irrig_mm)]
  testthat::expect_true(all(fin_mm >= 0))
  # Output is sorted by (year, lon, lat, item_cbs_code).
  ord_full <- full[
    order(full$year, full$lon, full$lat, full$item_cbs_code),
    ,
    drop = FALSE
  ]
  testthat::expect_identical(
    full[, c("year", "lon", "lat", "item_cbs_code")],
    ord_full[, c("year", "lon", "lat", "item_cbs_code")]
  )
})

testthat::test_that("area validation, coordinate rounding, unbalanced drop, and rainfed-only/zero-ha cases work", {
  # Duplicate rows differing only in 4th decimal round to 0.25 and sum hectares.
  dup_areas <- tibble::tribble(
    ~lon,   ~lat,   ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    0.2501, 0.2499, "ARM-1991-2025", 56L,             2010L, 10,          5,
    0.2499, 0.2501, "ARM-1991-2025", 56L,             2010L, 20,          15
  )
  checked <- whep:::.lid_check_areas(dup_areas)
  testthat::expect_equal(nrow(checked), 1L)
  testthat::expect_equal(checked$lon, 0.25)
  testthat::expect_equal(checked$lat, 0.25)
  testthat::expect_equal(checked$rainfed_ha, 30)
  testthat::expect_equal(checked$irrigated_ha, 20)
  testthat::expect_identical(checked$item_cbs_code, 2514L)

  # Balanced rows pass through .lid_drop_unbalanced() unchanged without message.
  testthat::expect_no_message(
    kept_bal <- whep:::.lid_drop_unbalanced(checked)
  )
  testthat::expect_identical(kept_bal, checked)

  # 0-row areas in .lid_check_areas() and .lid_regime_keys() carry restricted access.
  a0 <- whep:::.mark_access(dup_areas[0L, ], "restricted")
  c0 <- whep:::.lid_check_areas(a0)
  testthat::expect_equal(nrow(c0), 0L)
  testthat::expect_true("item_cbs_code" %in% names(c0))
  testthat::expect_identical(whep::whep_data_access(c0), "restricted")

  rk0 <- whep:::.lid_regime_keys(c0)
  testthat::expect_equal(nrow(rk0), 0L)
  testthat::expect_true("water_regime" %in% names(rk0))
  testthat::expect_identical(whep::whep_data_access(rk0), "restricted")

  # Invalid area inputs abort cleanly.
  bad_cases <- list(
    dplyr::mutate(dup_areas[1L, ], rainfed_ha = -1),
    dplyr::mutate(dup_areas[1L, ], irrigated_ha = -0.1),
    dplyr::mutate(dup_areas[1L, ], polity_code = NA_character_),
    dplyr::mutate(dup_areas[1L, ], polity_code = "   "),
    dplyr::mutate(dup_areas[1L, ], lon = NA_real_),
    dplyr::mutate(dup_areas[1L, ], year = NA_integer_)
  )
  for (bc in bad_cases) {
    testthat::expect_error(
      whep:::.lid_check_areas(bc),
      class = "whep_lpjml_irrig_depth_areas"
    )
  }
  testthat::expect_error(
    whep:::.lid_check_areas(dplyr::select(dup_areas, -"irrigated_ha")),
    "regime_areas"
  )

  # Rainfed-only areas produce only rainfed rows (0 mm, NA crop, run vintage).
  rf_only <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_prod_code = 56L,
    year = 2010L,
    rainfed_ha = 25,
    irrigated_ha = 0
  )
  out_rf <- whep:::.lpjml_irrig_depth(rf_only, data = .lid_data())
  testthat::expect_equal(nrow(out_rf), 1L)
  testthat::expect_identical(out_rf$water_regime, "rainfed")
  testthat::expect_equal(out_rf$irrig_mm, 0)
  testthat::expect_true(is.na(out_rf$lpjml_crop))
  testthat::expect_identical(out_rf$method_irrig_depth, "rainfed_regime")

  # Zero-hectare areas produce 0 rows with full 12-column schema.
  zero_ha <- dplyr::mutate(rf_only, rainfed_ha = 0, irrigated_ha = 0)
  out_z <- whep:::.lpjml_irrig_depth(zero_ha, data = .lid_data())
  testthat::expect_equal(nrow(out_z), 0L)
  testthat::expect_true(all(
    c("water_regime", "irrig_mm", "method_irrig_depth", "lpjml_version") %in%
      names(out_z)
  ))

  # Year absent from crop data aborts with whep_lpjml_irrig_depth_vintage (0 vintages).
  absent_yr <- dplyr::mutate(rf_only, year = 2099L, irrigated_ha = 5)
  testthat::expect_error(
    whep:::.lpjml_irrig_depth(absent_yr, data = .lid_data()),
    class = "whep_lpjml_irrig_depth_vintage"
  )
})

testthat::test_that("cube, band, stand, weight, and duplicate-key guards cover every failure arm", {
  # .lid_crop_prototype() matches exact schema and column types of .lid_crop_depth().
  proto <- whep:::.lid_crop_prototype()
  crop <- whep:::.lid_crop_depth(data = .lid_data())
  testthat::expect_identical(names(proto), names(crop))
  testthat::expect_identical(
    vapply(proto, typeof, character(1L)),
    vapply(crop, typeof, character(1L))
  )

  # All-zero stand_frac yields a 0-row crop table matching prototype.
  zero_stands <- .lid_stands()
  zero_stands$stand_frac <- 0
  zero_stands$peak_mm <- 0
  d_zero <- .lid_data(stands = zero_stands)
  crop_z <- whep:::.lid_band_depth(
    d_zero$airrig_month,
    d_zero$stand_frac,
    d_zero$vintage
  )
  testthat::expect_equal(nrow(crop_z), 0L)
  testthat::expect_identical(names(crop_z), names(proto))

  # Extra years in stand_frac beyond airrig_month do NOT trigger a gap error.
  d_extra_sf <- .lid_data()
  d_extra_sf$stand_frac <- dplyr::bind_rows(
    d_extra_sf$stand_frac,
    .lid_stand_frac(year = 2011L)
  )
  crop_ex <- whep:::.lid_crop_depth(data = d_extra_sf)
  testthat::expect_true(all(crop_ex$year == 2010L))

  # Missing crop band in stand_frac aborts whep_lpjml_irrig_depth_bands.
  d_miss_sf <- .lid_data()
  d_miss_sf$stand_frac <- d_miss_sf$stand_frac[
    d_miss_sf$stand_frac$band_name != "irrigated pulses",
  ]
  testthat::expect_error(
    whep:::.lid_crop_depth(data = d_miss_sf),
    class = "whep_lpjml_irrig_depth_bands"
  )

  # Missing required columns in airrig_month or stand_frac abort.
  d_bad_col <- .lid_data()
  d_bad_col$stand_frac <- dplyr::select(d_bad_col$stand_frac, -"band_name")
  testthat::expect_error(
    whep:::.lid_crop_depth(data = d_bad_col),
    "stand_frac"
  )

  # 13 monthly rows for a stand aborts whep_lpjml_irrig_depth_months.
  d_13 <- .lid_data()
  extra_m <- d_13$airrig_month[
    d_13$airrig_month$band_name == "irrigated maize" &
      d_13$airrig_month$lon == 0.25 &
      d_13$airrig_month$month == 1L,
  ]
  d_13$airrig_month <- dplyr::bind_rows(d_13$airrig_month, extra_m)
  testthat::expect_error(
    whep:::.lid_crop_depth(data = d_13),
    class = "whep_lpjml_irrig_depth_months"
  )

  # 0-row monthly input to .lid_annual_depth() preserves access.
  m0 <- whep::whep_carry_access(
    tibble::tibble(
      lon = double(),
      lat = double(),
      year = integer(),
      month = integer(),
      band_name = character(),
      airrig_stand_mm = double(),
      stand_frac = double(),
      data_access = character()
    ) |>
      whep:::.mark_access("restricted")
  )
  a0 <- whep:::.lid_annual_depth(m0)
  testthat::expect_equal(nrow(a0), 0L)
  testthat::expect_identical(whep::whep_data_access(a0), "restricted")

  # .lid_has_irrigated_stand() boundary arms.
  testthat::expect_identical(
    whep:::.lid_has_irrigated_stand(
      c(0.2, 0, -0.1, NA_real_, Inf, 0.2, 0.2),
      c(100, 100, 100, 100, 100, NA_real_, Inf)
    ),
    c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE)
  )

  # Duplicate crop rows abort .lid_item_depth().
  testthat::expect_error(
    whep:::.lid_item_depth(.lid_areas(), dplyr::bind_rows(crop, crop[1L, ])),
    class = "whep_lpjml_irrig_depth_duplicate_crop"
  )

  # Missing or NA irrigated_ha weights abort .lid_cbs_depth().
  items_ok <- whep:::.lid_item_depth(.lid_areas(), crop)
  testthat::expect_error(
    whep:::.lid_cbs_depth(dplyr::select(items_ok, -"irrigated_ha")),
    class = "whep_lpjml_irrig_depth_weights"
  )
  items_na_w <- items_ok
  items_na_w$irrigated_ha[1L] <- NA_real_
  testthat::expect_error(
    whep:::.lid_cbs_depth(items_na_w),
    class = "whep_lpjml_irrig_depth_weights"
  )

  # All-zero irrigated_ha in .lid_cbs_depth() returns 0 rows carrying access.
  items_z <- whep:::.mark_access(
    dplyr::mutate(items_ok, irrigated_ha = 0),
    "restricted"
  )
  cbs_z <- whep:::.lid_cbs_depth(items_z)
  testthat::expect_equal(nrow(cbs_z), 0L)
  testthat::expect_identical(whep::whep_data_access(cbs_z), "restricted")

  # Duplicate CBS rows abort .lid_regime_rows().
  areas_chk <- whep:::.lid_check_areas(.lid_areas())
  cbs_ok <- whep:::.lid_cbs_depth(
    whep:::.lid_item_depth(areas_chk[areas_chk$irrigated_ha > 0, ], crop)
  )
  testthat::expect_error(
    whep:::.lid_regime_rows(
      dplyr::bind_rows(cbs_ok, cbs_ok[1L, ]),
      areas_chk,
      .lid_vintage()
    ),
    class = "whep_lpjml_irrig_depth_duplicate_cbs"
  )

  # Unknown lpjml_basis in regime_yield_crop_mapping aborts .lid_item_bands().
  testthat::local_mocked_bindings(
    .lid_known_basis = function() c("direct", "direct_aggregate"),
    .package = "whep"
  )
  testthat::expect_error(
    whep:::.lid_item_bands(),
    class = "whep_lpjml_irrig_depth_items"
  )
})

testthat::test_that("run_dir pipeline, WHEP_LPJML_RUN_DIR override, run labels, and offline NetCDF metadata work", {
  # 1. Mocked run_dir multi-year path (both explicit years and years = NULL).
  run <- withr::local_tempdir()
  file.create(file.path(run, "cft_airrig_month.nc"))
  file.create(file.path(run, "cftfrac.nc"))

  state <- new.env(parent = emptyenv())
  state$calls <- list()
  testthat::local_mocked_bindings(
    .lid_run_vintage = function(run_dir) .lid_vintage(),
    .lid_run_years = function(run_dir) c(2009L, 2010L),
    read_lpjml_hydrology = function(what, run_dir = NULL, years = NULL, ...) {
      state$calls[[length(state$calls) + 1L]] <- list(
        what = what,
        years = years
      )
      if (identical(what, "cft_airrig_month")) {
        .lid_airrig(year = years)
      } else {
        .lid_stand_frac(year = years)
      }
    },
    .package = "whep"
  )

  crop_all <- whep:::.lid_crop_depth(run_dir = run)
  testthat::expect_setequal(unique(crop_all$year), c(2009L, 2010L))
  testthat::expect_equal(length(state$calls), 4L)

  # WHEP_LPJML_RUN_DIR env var drives derivation even when pin is registered.
  withr::local_envvar(WHEP_LPJML_RUN_DIR = run)
  testthat::local_mocked_bindings(
    .lid_pin_registered = function() TRUE,
    .read_lpjml_pin = function(...) {
      cli::cli_abort("pin should not be read", class = "lid_test_pin_used")
    },
    .package = "whep"
  )
  out_env <- whep:::.lpjml_irrig_depth(.lid_areas(2010L))
  testthat::expect_equal(.lid_row(out_env, 0.25, 2514L)$irrig_mm, 120)

  # Missing cftfrac.nc aborts whep_lpjml_irrig_depth_no_run.
  run_no_sf <- withr::local_tempdir()
  file.create(file.path(run_no_sf, "cft_airrig_month.nc"))
  testthat::expect_error(
    whep:::.lid_resolve_run_dir(run_no_sf),
    class = "whep_lpjml_irrig_depth_no_run"
  )

  # Non-existent run_dir aborts with missing cft_airrig_month.nc vintage error.
  testthat::expect_error(
    whep:::.lid_resolve_run_dir(file.path(run, "does_not_exist")),
    class = "whep_lpjml_irrig_depth_vintage"
  )

  # Unset run_dir and empty WHEP_LPJML_RUN_DIR aborts whep_lpjml_irrig_depth_no_run.
  withr::with_envvar(
    c(WHEP_LPJML_RUN_DIR = ""),
    testthat::expect_error(
      whep:::.lid_resolve_run_dir(NULL),
      class = "whep_lpjml_irrig_depth_no_run"
    )
  )

  # Bad WHEP_LPJML_RUN_DIR (no cft_airrig_month.nc) aborts, never falls back to pin.
  run_old <- withr::local_tempdir()
  file.create(file.path(run_old, "cftfrac.nc"))
  withr::local_envvar(WHEP_LPJML_RUN_DIR = run_old)
  testthat::expect_error(
    whep:::.lid_run_dir_or_pin(NULL),
    class = "whep_lpjml_irrig_depth_vintage"
  )

  # .lid_run_label() and .lid_attr() arms.
  testthat::expect_identical(
    whep:::.lid_run_label(
      file.path("runs", "direct_run"),
      "Mon Aug 31 14:13:10 2026: ./bin/lpjml"
    ),
    "direct_run, started Mon Aug 31 14:13:10 2026"
  )
  testthat::expect_identical(
    whep:::.lid_run_label(file.path("runs", "direct_run"), "no timestamp"),
    "direct_run"
  )
  testthat::expect_identical(
    whep:::.lid_run_label(file.path("runs", "direct_run"), NA_character_),
    "direct_run"
  )
  testthat::expect_true(is.na(whep:::.lid_attr("missing", list(a = "x"))))
  testthat::expect_identical(whep:::.lid_attr("a", list(a = "x")), "x")
})

testthat::test_that(".lid_file_attrs and .lid_run_years read offline NetCDF metadata and guard missing source", {
  testthat::skip_if_not_installed("ncdf4")
  nc_dir <- withr::local_tempdir()
  nc_ok <- file.path(nc_dir, "cft_airrig_month.nc")
  dim_t <- ncdf4::ncdim_def(
    "time",
    "days since 1901-01-01",
    seq_len(24L) * 30 - 15
  )
  var_v <- ncdf4::ncvar_def("irrig", "mm/month", list(dim_t), -9999)
  con <- ncdf4::nc_create(nc_ok, var_v)
  ncdf4::ncatt_put(con, 0, "source", "LPJmL C Version 6.1.1")
  ncdf4::ncatt_put(con, 0, "GIT_hash", "deadbeef")
  ncdf4::ncatt_put(
    con,
    0,
    "history",
    "Mon Aug 31 14:13:10 2026: ./bin/lpjml config.json"
  )
  ncdf4::nc_close(con)

  got_attrs <- whep:::.lid_file_attrs(nc_ok)
  testthat::expect_identical(got_attrs$source, "LPJmL C Version 6.1.1")
  testthat::expect_identical(got_attrs$GIT_hash, "deadbeef")
  testthat::expect_identical(whep:::.lid_run_years(nc_dir), c(1901L, 1902L))

  # Missing `source` global attribute aborts whep_lpjml_irrig_depth_vintage.
  nc_nosrc <- file.path(nc_dir, "no_source.nc")
  con2 <- ncdf4::nc_create(nc_nosrc, var_v)
  ncdf4::ncatt_put(con2, 0, "GIT_hash", "deadbeef")
  ncdf4::nc_close(con2)
  testthat::expect_error(
    whep:::.lid_file_attrs(nc_nosrc),
    class = "whep_lpjml_irrig_depth_vintage"
  )
})

testthat::test_that(".lid_drop_unbalanced informs cleanly for single and multiple unbalanced items", {
  base_areas <- .lid_areas()
  one_orphan <- dplyr::bind_rows(
    base_areas,
    tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      polity_code = "ARM-1991-2025",
      item_prod_code = 885L,
      rainfed_ha = 10,
      irrigated_ha = 5,
      year = 2010L
    )
  )
  two_orphans <- dplyr::bind_rows(
    one_orphan,
    tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      polity_code = "ARM-1991-2025",
      item_prod_code = 888L,
      rainfed_ha = 3,
      irrigated_ha = 2,
      year = 2010L
    )
  )

  testthat::expect_message(
    chk1 <- whep:::.lid_check_areas(one_orphan),
    regexp = "Production item 885 has no commodity balance item",
    class = "whep_lpjml_irrig_depth_unbalanced"
  )
  testthat::expect_false(885L %in% chk1$item_prod_code)
  testthat::expect_identical(nrow(chk1), nrow(base_areas))

  testthat::expect_message(
    chk2 <- whep:::.lid_check_areas(two_orphans),
    regexp = "Production items 885 and 888 have no commodity balance item",
    class = "whep_lpjml_irrig_depth_unbalanced"
  )
  testthat::expect_false(any(c(885L, 888L) %in% chk2$item_prod_code))
  testthat::expect_identical(nrow(chk2), nrow(base_areas))

  # End-to-end .lpjml_irrig_depth drops orphan items without crashing and keeps
  # balanced outputs unchanged.
  expected <- whep:::.lpjml_irrig_depth(base_areas, data = .lid_data())
  testthat::expect_message(
    actual <- whep:::.lpjml_irrig_depth(two_orphans, data = .lid_data()),
    class = "whep_lpjml_irrig_depth_unbalanced"
  )
  testthat::expect_identical(actual, expected)
})

testthat::test_that(".lid_check_twelve_months rejects out-of-range, NA, fractional, and non-numeric months", {
  gid_one <- rep(1L, 12L)
  bad_months <- list(
    c(seq_len(11L), 13L),
    c(seq_len(11L), 0L),
    c(seq_len(11L), NA_integer_),
    c(seq_len(11L), 1.5),
    as.character(seq_len(12L))
  )
  for (bm in bad_months) {
    testthat::expect_error(
      whep:::.lid_check_twelve_months(bm, gid_one, 1L),
      class = "whep_lpjml_irrig_depth_months"
    )
  }

  # Slow path with one valid stand and one invalid stand aborts on the bad stand.
  mixed_m <- c(seq_len(12L), seq_len(11L), 13L)
  mixed_g <- c(rep(1L, 12L), rep(2L, 12L))
  testthat::expect_error(
    whep:::.lid_check_twelve_months(mixed_m, mixed_g, 2L),
    regexp = "1 crop stand does not carry",
    class = "whep_lpjml_irrig_depth_months"
  )

  # End-to-end .lid_crop_depth rejects an out-of-range month 13 and NA month.
  d13 <- .lid_data()
  idx_m12 <- which(
    d13$airrig_month$band_name == "irrigated maize" &
      d13$airrig_month$lon == 0.25 &
      d13$airrig_month$month == 12L
  )
  d13$airrig_month$month[idx_m12] <- 13L
  testthat::expect_error(
    whep:::.lid_crop_depth(data = d13),
    class = "whep_lpjml_irrig_depth_months"
  )

  d_na <- .lid_data()
  d_na$airrig_month$month[idx_m12] <- NA_integer_
  testthat::expect_error(
    whep:::.lid_crop_depth(data = d_na),
    class = "whep_lpjml_irrig_depth_months"
  )
})

testthat::test_that(".lid_check_area_values rejects non-finite coordinates and hectares", {
  row1 <- .lid_areas()[1L, ]
  nonfinite_cases <- list(
    dplyr::mutate(row1, rainfed_ha = Inf),
    dplyr::mutate(row1, rainfed_ha = -Inf),
    dplyr::mutate(row1, irrigated_ha = Inf),
    dplyr::mutate(row1, irrigated_ha = -Inf),
    dplyr::mutate(row1, lon = Inf),
    dplyr::mutate(row1, lon = -Inf),
    dplyr::mutate(row1, lat = Inf),
    dplyr::mutate(row1, lat = -Inf)
  )
  for (bad_row in nonfinite_cases) {
    testthat::expect_error(
      whep:::.lid_check_areas(bad_row),
      class = "whep_lpjml_irrig_depth_areas"
    )
  }
})

testthat::test_that(".lpjml_irrig_depth handles 0-row areas cleanly and carries restricted access", {
  ref_out <- whep:::.lpjml_irrig_depth(.lid_areas(), data = .lid_data())
  empty_areas <- .lid_areas()[0L, ]

  # Empty input with data = NULL returns typed 0-row schema without reading pin/run.
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  testthat::local_mocked_bindings(
    .lid_pin_registered = function() FALSE,
    .package = "whep"
  )
  out_empty <- whep:::.lpjml_irrig_depth(empty_areas)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_identical(names(out_empty), names(ref_out))
  testthat::expect_identical(
    vapply(out_empty, typeof, character(1L)),
    vapply(ref_out, typeof, character(1L))
  )

  # Restricted provenance carries from both areas and data on 0-row output.
  res_empty <- whep:::.mark_access(empty_areas, "restricted")
  out_res <- whep:::.lpjml_irrig_depth(res_empty, data = .lid_data())
  testthat::expect_identical(nrow(out_res), 0L)
  testthat::expect_identical(whep::whep_data_access(out_res), "restricted")

  d_res <- .lid_data()
  d_res$airrig_month <- whep:::.mark_access(d_res$airrig_month, "restricted")
  out_dres <- whep:::.lpjml_irrig_depth(empty_areas, data = d_res)
  testthat::expect_identical(nrow(out_dres), 0L)
  testthat::expect_identical(whep::whep_data_access(out_dres), "restricted")

  # Areas filtered to 0 rows by `years` also return the typed 0-row schema.
  out_yr0 <- whep:::.lpjml_irrig_depth(
    .lid_areas(2010L),
    years = 2015L,
    data = .lid_data()
  )
  testthat::expect_identical(nrow(out_yr0), 0L)
  testthat::expect_identical(names(out_yr0), names(ref_out))
})
