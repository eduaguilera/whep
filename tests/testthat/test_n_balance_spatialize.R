# Helper fixtures --------------------------------------------------------------

.nbs_country_totals <- function() {
  tibble::tribble(
    ~year, ~area_code, ~n_t,
    2010L, 10L, 100
  )
}

.nbs_crop_shares <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~area_share,
    2010L, 10L, 2511L, 0.7, # wheat, item_prod_code 15
    2010L, 10L, 2807L, 0.3 # rice, item_prod_code 27
  )
}

.nbs_cell_polity <- function() {
  tibble::tribble(
    ~lon, ~lat, ~area_code, ~polity_frac, ~cell_area_ha,
    0.25, 50.25, 10L, 1, 3000,
    0.75, 50.25, 10L, 1, 3000
  )
}

# A polycell-support-shaped feed for the same grid: one border cell shared
# between polities 10 and 20, one interior cell. Land is deliberately BELOW the
# whole-cell area in both cells (inland water and ice are territory, not land)
# and the two cells hold different absolute land, so that
#   a share of the cell's LAND      (10 takes 1800/2400 = 0.75 and 2000/2000 = 1)
#   a share of the WHOLE cell       (1800/3000 = 0.6 and 2000/3000 = 0.667)
#   an absolute area                (1800 and 2000)
# are three different weights and no test can pass on two of them at once.
.nbs_support <- function() {
  tibble::tribble(
    ~lon, ~lat, ~area_code, ~land_area_ha, ~cell_area_ha,
    0.25, 50.25, 10L, 1800, 3000,
    0.25, 50.25, 20L, 600, 3000,
    0.75, 50.25, 10L, 2000, 3000
  )
}

# The same support with `polity_frac` alongside `land_area_ha`, so an explicit
# `split` has both keys available and cannot be satisfied by accident. The two
# keys disagree on the border cell: the subcell count says 0.5/0.5, the
# measured land says 0.75/0.25.
.nbs_support_both <- function() {
  dplyr::mutate(.nbs_support(), polity_frac = c(0.5, 0.5, 1))
}

.nbs_crop_patterns <- function() {
  tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L, 0.6, # wheat
    0.75, 50.25, 15L, 0.2,
    0.25, 50.25, 27L, 0.1, # rice
    0.75, 50.25, 27L, 0.3
  )
}

.nbs_type_cropland <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~luh2_type, ~type_ha, ~type_irrig_ha,
    0.25, 50.25, 2010L, "c3ann", 1000, 100,
    0.75, 50.25, 2010L, "c3ann", 1000, 50,
    0.25, 50.25, 2010L, "c4ann", 200, 0
  )
}

# The spatialization engine's inputs for the same two cells (the crop
# allocation the grid step places nitrogen by, R/crop_allocation.R): national
# harvested area per polity and crop, the crop patterns above and each cell's
# cropland (1200 and 1000 ha, the type_cropland totals).
.nbs_country_areas <- function(
  items = c(15L, 27L),
  area_codes = c(10L, 20L, 277L)
) {
  tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2010L, 10L,        15L,             600,
    2010L, 10L,        27L,             300,
    2010L, 20L,        15L,             100,
    2010L, 20L,        27L,             50,
    2010L, 277L,       15L,             600,
    2010L, 277L,       27L,             300
  ) |>
    dplyr::filter(
      .data$item_prod_code %in% items,
      .data$area_code %in% area_codes
    )
}

.nbs_gridded_cropland <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~year, ~cropland_ha,
    0.25, 50.25, 2010L, 1200,
    0.75, 50.25, 2010L, 1000
  )
}

.nbs_grid_data <- function(
  patterns = .nbs_crop_patterns(),
  areas = NULL,
  area_codes = c(10L, 20L, 277L)
) {
  areas <- areas %||% .nbs_country_areas(area_codes = area_codes)
  list(
    engine_inputs = list(
      country_areas = areas,
      crop_patterns = patterns,
      gridded_cropland = .nbs_gridded_cropland()
    ),
    fodder_patterns = .ca_fodder_patterns()
  )
}

# The allocation's share of a polity-crop on each cell, built on the support
# the grid step builds it on, for the expectations below.
.nbs_alloc <- function(cell_polity, key, data = NULL) {
  data <- data %||% .nbs_grid_data(area_codes = unique(cell_polity$area_code))
  support <- whep:::.n_allocation_support(whep:::.n_cell_frac(cell_polity, key))
  whep:::.crop_allocation(2010L, support, data)
}

.nbs_share <- function(alloc, area, item, lon) {
  w <- alloc$weights
  w$area_weight[w$area_code == area & w$item_prod_code == item & w$lon == lon]
}

# build_cell_polity --------------------------------------------------------

# The crosswalk is a pin since whep#694, so the DEFAULT route is the pin and
# the env var is only an override. The pin is never fetched here: it is mocked,
# so this stays offline (the fetch would also make the suite depend on a host
# being up, whep#490).
.nbs_pin_payload <- function() {
  tibble::tribble(
    ~lon,  ~lat, ~area_code, ~polity_frac,
    0.25, 50.25,       114L,          1.0
  )
}

testthat::test_that("build_cell_polity reads the pin by default", {
  withr::local_envvar(WHEP_POLITY_FRACTION_PATH = "")
  asked <- NULL
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) {
      asked <<- file_alias
      .nbs_pin_payload()
    },
    .package = "whep"
  )

  result <- whep::build_cell_polity()

  testthat::expect_equal(asked, "spatialize-cell-polity-fraction")
  testthat::expect_equal(result$area_code, 114L)
  testthat::expect_true(all(result$cell_area_ha > 0))
})

testthat::test_that("the pin alias is the one frozen in whep_inputs", {
  # A pin the registry does not carry would resolve to no version at all, and
  # `whep_read_file()` would fail at the board rather than here.
  testthat::expect_true(
    whep:::.cell_polity_pin() %in% whep::whep_inputs$alias
  )
})

testthat::test_that("an env var override wins over the pin", {
  path <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(
    tibble::tribble(
      ~lon,  ~lat, ~area_code, ~polity_frac,
      1.25, 40.25,       203L,          1.0
    ),
    path
  )
  withr::local_envvar(WHEP_POLITY_FRACTION_PATH = path)
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      testthat::fail("the pin must not be read when the override is set")
    },
    .package = "whep"
  )

  testthat::expect_equal(whep::build_cell_polity()$area_code, 203L)
})

testthat::test_that("a missing override path aborts, and says so", {
  testthat::expect_error(
    whep::build_cell_polity(polity_fraction_path = "/nowhere/absent.parquet"),
    "not found"
  )
})

testthat::test_that("an unreachable pin names both routes", {
  withr::local_envvar(WHEP_POLITY_FRACTION_PATH = "")
  testthat::local_mocked_bindings(
    whep_read_file = function(...) cli::cli_abort("board is down"),
    .package = "whep"
  )

  testthat::expect_error(
    whep::build_cell_polity(),
    "WHEP_POLITY_FRACTION_PATH"
  )
})

testthat::test_that("the example fixture runs offline and is well formed", {
  testthat::skip_if_not_installed("pointblank")
  withr::local_envvar(WHEP_POLITY_FRACTION_PATH = "")
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      testthat::fail("example = TRUE must not read the pin")
    },
    .package = "whep"
  )

  result <- whep::build_cell_polity(example = TRUE)

  pointblank::expect_col_exists(
    result,
    c("lon", "lat", "area_code", "polity_frac", "cell_area_ha")
  )
  sums <- result |>
    dplyr::summarise(total = sum(polity_frac), .by = c(lon, lat))
  pointblank::expect_col_vals_equal(sums, columns = "total", value = 1)
})

testthat::test_that("build_cell_polity adds cell_area_ha from latitude", {
  testthat::skip_if_not_installed("pointblank")
  path <- withr::local_tempfile(fileext = ".parquet")
  raw <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~polity_frac,
    0.25, 50.25, 10L, 1,
    0.75, 50.25, 10L, 0.5
  )
  nanoparquet::write_parquet(raw, path)

  result <- whep::build_cell_polity(polity_fraction_path = path)

  pointblank::expect_col_exists(
    result,
    c("lon", "lat", "area_code", "polity_frac", "cell_area_ha")
  )
  testthat::expect_equal(nrow(result), 2L)
  testthat::expect_true(all(result$cell_area_ha > 0))
})

# The grid is rasterized from regions.csv, so it carries reporting-area codes
# that are folded away in polity_area_crosswalk: 212 Syria and 299 Palestine
# both live in bucket 999, and 277 South Sudan in bucket 206 alongside 276
# Sudan. On the cell_polity_fraction parquet regenerated in whep#694, 276 and
# 277 are the two such codes left and they cover 881 cells; both are invisible
# to the polity-keyed national tables every gridded consumer joins against.
# (212 and 299 became buckets of their own with the Rest-of-World un-fold,
# whep#628, so this fixture keeps testing the mechanism, not that census.)
.nbs_off_bucket_grid <- function() {
  tibble::tribble(
    ~lon,  ~lat, ~area_code, ~polity_frac,
    0.25, 50.25,       212L,          1.0,
    0.75, 50.25,       299L,          0.4,
    0.75, 50.25,        68L,          0.6,
    1.25, 50.25,       276L,          0.7,
    1.25, 50.25,       277L,          0.3
  )
}

.nbs_write_grid <- function(raw, envir = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".parquet", .local_envir = envir)
  nanoparquet::write_parquet(raw, path)
  path
}

testthat::test_that("build_cell_polity keeps unfolded grid codes silent", {
  path <- .nbs_write_grid(.nbs_off_bucket_grid())

  result <- testthat::expect_no_warning(
    whep::build_cell_polity(polity_fraction_path = path)
  )
  testthat::expect_equal(result$area_code, c(212L, 299L, 68L, 276L, 277L))
})

testthat::test_that("build_cell_polity keeps on-bucket grids silent", {
  path <- .nbs_write_grid(
    dplyr::filter(.nbs_off_bucket_grid(), area_code == 68L)
  )

  testthat::expect_no_warning(
    whep::build_cell_polity(polity_fraction_path = path)
  )
})

testthat::test_that("area_key = polity_area preserves unfolded areas", {
  testthat::skip_if_not_installed("pointblank")
  path <- .nbs_write_grid(.nbs_off_bucket_grid())

  result <- whep::build_cell_polity(
    polity_fraction_path = path,
    area_key = "polity_area"
  )

  pointblank::expect_col_vals_in_set(
    result,
    columns = "area_code",
    set = c(68L, 212L, 276L, 277L, 299L)
  )
  sudan <- dplyr::filter(result, lon == 1.25)
  testthat::expect_equal(nrow(sudan), 2L)
  testthat::expect_setequal(sudan$area_code, c(276L, 277L))
  testthat::expect_equal(sum(sudan$polity_frac), 1)
})

testthat::test_that("area_key = polity_area conserves each cell's fractions", {
  testthat::skip_if_not_installed("pointblank")
  path <- .nbs_write_grid(.nbs_off_bucket_grid())

  result <- whep::build_cell_polity(
    polity_fraction_path = path,
    area_key = "polity_area"
  )

  sums <- result |>
    dplyr::summarise(total = sum(polity_frac), .by = c(lon, lat))
  pointblank::expect_col_vals_equal(sums, columns = "total", value = 1)
  # No cell is lost and no code appears twice in one cell.
  testthat::expect_equal(
    nrow(dplyr::distinct(result, lon, lat)),
    nrow(dplyr::distinct(.nbs_off_bucket_grid(), lon, lat))
  )
  testthat::expect_equal(
    nrow(dplyr::distinct(result, lon, lat, area_code)),
    nrow(result)
  )
})

testthat::test_that("area_key = polity_area emits no off-bucket code", {
  path <- .nbs_write_grid(.nbs_off_bucket_grid())

  result <- whep::build_cell_polity(
    polity_fraction_path = path,
    area_key = "polity_area"
  )

  testthat::expect_equal(whep:::.cell_polity_off_bucket(result), integer(0))
})

# A crosswalk rasterized through a retired regions.csv (whep#694) -----------

# The fixture is the real defect in miniature: Ethiopia `62`, Sudan (former)
# `206` and Andorra `6` are codes today's regions.csv has no row for, so the
# producer cannot emit them, and every consumer that adopted such a copy
# deleted those countries' whole national totals.
.nbs_retired_grid_path <- function() {
  testthat::test_path("fixtures", "cell_polity_retired_codes.parquet")
}

testthat::test_that("build_cell_polity refuses a retired-vocabulary grid", {
  # Since the default is a pin, the override is the route that can go stale --
  # which is what this check is for now.
  testthat::expect_error(
    whep::build_cell_polity(
      polity_fraction_path = .nbs_retired_grid_path()
    ),
    class = "whep_stale_cell_polity_grid"
  )
})

testthat::test_that("a retired-vocabulary PIN payload is refused too", {
  # `version =` can ask the board for an older version, so the check cannot be
  # scoped to the override route only. The message has to name the pin rather
  # than a path.
  withr::local_envvar(WHEP_POLITY_FRACTION_PATH = "")
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      nanoparquet::read_parquet(.nbs_retired_grid_path())
    },
    .package = "whep"
  )

  err <- testthat::expect_error(
    whep::build_cell_polity(),
    class = "whep_stale_cell_polity_grid"
  )
  testthat::expect_match(
    conditionMessage(err),
    "spatialize-cell-polity-fraction"
  )
})

testthat::test_that("the refusal names every retired code, and only those", {
  raw <- nanoparquet::read_parquet(.nbs_retired_grid_path())

  testthat::expect_equal(
    whep:::.cell_polity_retired_codes(raw),
    c(62L, 206L)
  )
})

testthat::test_that("the retired-vocabulary check fires under both area keys", {
  # `"polity_area"` re-keys 206 onto a bucket that does exist, so a check run
  # after the re-key would pass on the very file that deletes Sudan.
  testthat::expect_error(
    whep::build_cell_polity(
      polity_fraction_path = .nbs_retired_grid_path(),
      area_key = "polity_area"
    ),
    class = "whep_stale_cell_polity_grid"
  )
})

testthat::test_that("a current-vocabulary grid passes the vintage check", {
  # The successors of the fixture's retired codes: ETH -> 238, SDN -> 276.
  path <- .nbs_write_grid(tibble::tribble(
    ~lon,  ~lat, ~area_code, ~polity_frac,
    38.25,  8.25,      238L,          1.0,
    30.25, 12.25,      276L,          0.7,
    30.25, 12.25,      114L,          0.3
  ))

  # Every code in the current-vocabulary grid is unfolded and on-bucket.
  result <- testthat::expect_no_warning(
    whep::build_cell_polity(polity_fraction_path = path)
  )

  testthat::expect_equal(sort(unique(result$area_code)), c(114L, 238L, 276L))
})

testthat::test_that("the vintage domain is present-day polity_area_crosswalk codes", {
  cw <- whep::polity_area_crosswalk
  open_end_year <- max(cw$polity_end_year, na.rm = TRUE)
  expected <- sort(unique(as.integer(cw$area_code[
    !is.na(cw$area_code) &
      !is.na(cw$polity_code) &
      !is.na(cw$polity_end_year) &
      cw$polity_end_year >= open_end_year
  ])))

  codes <- whep:::.current_grid_area_codes()
  testthat::expect_equal(codes, expected)
  testthat::expect_false(any(c(62L, 206L) %in% codes))
  testthat::expect_true(all(c(6L, 238L, 276L) %in% codes))
})

testthat::test_that("build_cell_polity rejects an unknown area_key", {
  path <- .nbs_write_grid(.nbs_off_bucket_grid())

  testthat::expect_error(
    whep::build_cell_polity(polity_fraction_path = path, area_key = "polity"),
    class = "rlang_error"
  )
})

# spatialize_country_n_to_crops --------------------------------------------

testthat::test_that("polity_crop resolution splits totals by area share", {
  testthat::skip_if_not_installed("pointblank")
  result <- whep::spatialize_country_n_to_crops(
    country_totals = .nbs_country_totals(),
    crop_shares = .nbs_crop_shares(),
    cell_polity = NULL,
    resolution = "polity_crop"
  )

  pointblank::expect_col_exists(
    result,
    c("year", "area_code", "item_cbs_code", "n_t")
  )
  testthat::expect_equal(sum(result$n_t), 100)
  wheat <- result$n_t[result$item_cbs_code == 2511L]
  rice <- result$n_t[result$item_cbs_code == 2807L]
  testthat::expect_equal(wheat, 70)
  testthat::expect_equal(rice, 30)
})

testthat::test_that(".n_warn_unmatched warns (not errors) for several codes", {
  # Regression: the "i" bullet interpolated `item_cbs_code{?s}: {codes}` with a
  # NUMERIC `codes` vector, so cli's make_quantity() hit stopifnot(length == 1)
  # and ABORTED whenever >= 2 crops were unmatched (770 of them for a real 2010
  # run). A warning about reallocation must never turn into an error.
  unmatched <- tibble::tibble(
    item_cbs_code = c(2511L, 2807L, 2513L),
    n_t = c(1, 2, 3)
  )

  testthat::expect_warning(
    result <- whep:::.n_warn_unmatched(unmatched),
    "no cells in the crop allocation"
  )
  # It must not raise a condition of class "error".
  testthat::expect_no_error(
    withCallingHandlers(
      whep:::.n_warn_unmatched(unmatched),
      warning = function(w) invokeRestart("muffleWarning")
    )
  )
})

testthat::test_that("polity_crop aborts rather than dropping a total with no crop shares", {
  shares <- dplyr::mutate(.nbs_crop_shares(), year = 2011L)

  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      country_totals = .nbs_country_totals(),
      crop_shares = shares,
      cell_polity = NULL,
      resolution = "polity_crop"
    ),
    "no crop-area shares"
  )
})

testthat::test_that("grid resolution conserves mass to the country total", {
  testthat::skip_if_not_installed("pointblank")
  result <- whep::spatialize_country_n_to_crops(
    country_totals = .nbs_country_totals(),
    crop_shares = .nbs_crop_shares(),
    cell_polity = .nbs_cell_polity(),
    resolution = "grid",
    data = .nbs_grid_data(area_codes = 10L)
  )

  pointblank::expect_col_exists(
    result,
    c("lon", "lat", "area_code", "year", "item_cbs_code", "n_t")
  )
  testthat::expect_equal(sum(result$n_t), sum(.nbs_country_totals()$n_t))
})

testthat::test_that("grid cells split within a crop by the crop allocation", {
  result <- whep::spatialize_country_n_to_crops(
    country_totals = .nbs_country_totals(),
    crop_shares = .nbs_crop_shares(),
    cell_polity = .nbs_cell_polity(),
    resolution = "grid",
    data = .nbs_grid_data(area_codes = 10L)
  )
  alloc <- .nbs_alloc(.nbs_cell_polity(), "polity_frac")

  wheat <- result[result$item_cbs_code == 2511L, ]
  # The engine's cell shares of the polity's 600 ha of wheat (item 15), the
  # weights the soil carbon inputs place the same wheat by.
  testthat::expect_equal(
    wheat$n_t[wheat$lon == 0.25],
    70 * .nbs_share(alloc, 10L, 15L, 0.25)
  )
  testthat::expect_equal(
    wheat$n_t[wheat$lon == 0.75],
    70 * .nbs_share(alloc, 10L, 15L, 0.75)
  )
  testthat::expect_equal(sum(wheat$n_t), 70)
})

# crop_shares whose second crop (barley, item_cbs_code 2513 -> item_prod_code
# 44) is absent from the crop-pattern raster below.
.nbs_crop_shares_unmatched <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~area_share,
    2010L, 10L, 2511L, 0.7, # wheat, item_prod_code 15 (in the raster)
    2010L, 10L, 2513L, 0.3 # barley, item_prod_code 44 (NOT in the raster)
  )
}

# crop_patterns carrying hectares only for wheat (item_prod_code 15); barley
# (44) is not placed by the allocation, triggering the cropland fallback.
.nbs_crop_patterns_wheat_only <- function() {
  tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L, 0.6,
    0.75, 50.25, 15L, 0.2
  )
}

.nbs_grid_data_unmatched <- function(area_codes = 10L) {
  .nbs_grid_data(
    patterns = .nbs_crop_patterns_wheat_only(),
    areas = .nbs_country_areas(15L, area_codes = area_codes)
  )
}

testthat::test_that("grid warns when a crop is absent from patterns", {
  testthat::expect_warning(
    whep::spatialize_country_n_to_crops(
      country_totals = .nbs_country_totals(),
      crop_shares = .nbs_crop_shares_unmatched(),
      cell_polity = .nbs_cell_polity(),
      resolution = "grid",
      data = .nbs_grid_data_unmatched()
    ),
    "2513"
  )
})

testthat::test_that("grid conserves mass when a crop is absent from patterns", {
  result <- suppressWarnings(
    whep::spatialize_country_n_to_crops(
      country_totals = .nbs_country_totals(),
      crop_shares = .nbs_crop_shares_unmatched(),
      cell_polity = .nbs_cell_polity(),
      resolution = "grid",
      data = .nbs_grid_data_unmatched()
    )
  )

  testthat::expect_equal(sum(result$n_t), sum(.nbs_country_totals()$n_t))
  wheat <- result$n_t[result$item_cbs_code == 2511L]
  barley <- result$n_t[result$item_cbs_code == 2513L]
  testthat::expect_equal(sum(wheat), 70)
  testthat::expect_equal(sum(barley), 30)
})

testthat::test_that("absent crop is spread across cropland cells by area", {
  result <- suppressWarnings(
    whep::spatialize_country_n_to_crops(
      country_totals = .nbs_country_totals(),
      crop_shares = .nbs_crop_shares_unmatched(),
      cell_polity = .nbs_cell_polity(),
      resolution = "grid",
      data = .nbs_grid_data_unmatched()
    )
  )

  barley <- result[result$item_cbs_code == 2513L, ]
  # The polity's cropland support: each cell's share of the crop area the
  # allocation places in the polity.
  fallback <- .nbs_alloc(
    .nbs_cell_polity(),
    "polity_frac",
    .nbs_grid_data_unmatched()
  )$fallback
  testthat::expect_equal(
    barley$n_t[barley$lon == 0.25],
    30 * fallback$cropland_weight[fallback$lon == 0.25]
  )
  testthat::expect_equal(
    barley$n_t[barley$lon == 0.75],
    30 * fallback$cropland_weight[fallback$lon == 0.75]
  )
})

testthat::test_that("grid aborts rather than dropping N when no fallback cropland exists", {
  # Polity 10 has no crop the allocation places, so no cropland support either.
  zero_cropland <- .nbs_grid_data(
    areas = dplyr::filter(
      .nbs_country_areas(),
      .data$area_code == 20L
    )
  )

  testthat::expect_error(
    suppressWarnings(
      whep::spatialize_country_n_to_crops(
        country_totals = .nbs_country_totals(),
        crop_shares = .nbs_crop_shares_unmatched(),
        cell_polity = .nbs_cell_polity(),
        resolution = "grid",
        data = zero_cropland
      )
    ),
    "no positive cropland"
  )
})

testthat::test_that("grid resolution requires cell_polity", {
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      country_totals = .nbs_country_totals(),
      crop_shares = .nbs_crop_shares(),
      cell_polity = NULL,
      resolution = "grid",
      data = .nbs_grid_data()
    ),
    "cell_polity"
  )
})

testthat::test_that("missing required columns abort with a clear message", {
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      country_totals = dplyr::select(.nbs_country_totals(), -n_t),
      crop_shares = .nbs_crop_shares(),
      cell_polity = NULL,
      resolution = "polity_crop"
    ),
    "country_totals"
  )
})

# C5: the polycell split key ------------------------------------------------

testthat::test_that("auto takes the measured land when the support carries it", {
  result <- whep::spatialize_country_n_to_crops(
    country_totals = .nbs_country_totals(),
    crop_shares = .nbs_crop_shares(),
    cell_polity = .nbs_support(),
    resolution = "grid",
    data = .nbs_grid_data(area_codes = c(10L, 20L))
  )

  testthat::expect_true(all(result$method_polity_split == "land_area_ha"))
})

testthat::test_that("auto prefers measured land when both keys are present", {
  # Without this the migration can be undone by preference order alone: `auto`
  # would keep choosing the coarser key on exactly the supports that carry the
  # finer one, and every caller would go on producing crosswalk numbers under a
  # migrated support.
  result <- whep::spatialize_country_n_to_crops(
    country_totals = .nbs_country_totals(),
    crop_shares = .nbs_crop_shares(),
    cell_polity = .nbs_support_both(),
    resolution = "grid",
    data = .nbs_grid_data(area_codes = c(10L, 20L))
  )
  wheat <- result$n_t[result$item_cbs_code == 2511L & result$lon == 0.25]
  alloc <- .nbs_alloc(.nbs_support_both(), "land_area_ha")

  testthat::expect_true(all(result$method_polity_split == "land_area_ha"))
  testthat::expect_equal(wheat, 70 * .nbs_share(alloc, 10L, 15L, 0.25))
})

testthat::test_that("auto takes polity_frac when there is no measured land", {
  result <- whep::spatialize_country_n_to_crops(
    country_totals = .nbs_country_totals(),
    crop_shares = .nbs_crop_shares(),
    cell_polity = .nbs_cell_polity(),
    resolution = "grid",
    data = .nbs_grid_data(area_codes = 10L)
  )

  testthat::expect_true(all(result$method_polity_split == "polity_frac"))
})

testthat::test_that("an explicit key the support lacks aborts, never downgrades", {
  # The failure this forbids: a caller asking for the geodesic split, being
  # handed subcell-count numbers, and having no way to tell afterwards.
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      country_totals = .nbs_country_totals(),
      crop_shares = .nbs_crop_shares(),
      cell_polity = .nbs_cell_polity(),
      resolution = "grid",
      split = "land_area_ha",
      data = .nbs_grid_data(area_codes = 10L)
    ),
    "land_area_ha"
  )
})

testthat::test_that("an explicit polity_frac is not upgraded either", {
  both <- whep::spatialize_country_n_to_crops(
    country_totals = .nbs_country_totals(),
    crop_shares = .nbs_crop_shares(),
    cell_polity = .nbs_support_both(),
    resolution = "grid",
    split = "polity_frac",
    data = .nbs_grid_data(area_codes = c(10L, 20L))
  )
  wheat <- both$n_t[both$item_cbs_code == 2511L & both$lon == 0.25]
  alloc <- .nbs_alloc(.nbs_support_both(), "polity_frac")
  land <- .nbs_alloc(.nbs_support_both(), "land_area_ha")

  testthat::expect_true(all(both$method_polity_split == "polity_frac"))
  # The allocation built on 0.5 of the border cell, not on its 0.75 of land.
  testthat::expect_equal(wheat, 70 * .nbs_share(alloc, 10L, 15L, 0.25))
  testthat::expect_false(isTRUE(all.equal(
    .nbs_share(alloc, 10L, 15L, 0.25),
    .nbs_share(land, 10L, 15L, 0.25)
  )))
})

testthat::test_that("the split key is a share of the cell's LAND", {
  result <- whep::spatialize_country_n_to_crops(
    country_totals = .nbs_country_totals(),
    crop_shares = .nbs_crop_shares(),
    cell_polity = .nbs_support(),
    resolution = "grid",
    data = .nbs_grid_data(area_codes = c(10L, 20L))
  )

  wheat <- result[result$item_cbs_code == 2511L, ]
  # Polity 10 holds 1800/2400 of cell1's land and 2000/2000 of cell2's: the
  # allocation is built on those shares as the engine's `cell_area_frac`.
  # Under `land_area_ha / cell_area_ha` they would be 0.6 and 0.667; under the
  # absolute area, 1800 and 2000.
  support <- whep:::.n_allocation_support(
    whep:::.n_cell_frac(.nbs_support(), "land_area_ha")
  )
  testthat::expect_equal(support$cell_area_frac, c(0.75, 0.25, 1))
  alloc <- .nbs_alloc(.nbs_support(), "land_area_ha")
  testthat::expect_equal(
    wheat$n_t[wheat$lon == 0.25],
    70 * .nbs_share(alloc, 10L, 15L, 0.25)
  )
  testthat::expect_equal(
    wheat$n_t[wheat$lon == 0.75],
    70 * .nbs_share(alloc, 10L, 15L, 0.75)
  )
})

testthat::test_that("an absolute area is not a normalised weight", {
  # Two interior cells, so both keys give every cell a fraction of exactly 1
  # and the grid output must be bit-identical to the crosswalk's. It is not if
  # `land_area_ha` itself is used as the weight, because the two cells carry
  # different absolute land: that is the ~11% signal this consumer exists to
  # catch cheaply.
  interior <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~land_area_ha, ~cell_area_ha,
    0.25, 50.25, 10L, 2400, 3000,
    0.75, 50.25, 10L, 2000, 3000
  )
  args <- list(
    country_totals = .nbs_country_totals(),
    crop_shares = .nbs_crop_shares(),
    resolution = "grid",
    data = .nbs_grid_data(area_codes = 10L)
  )
  old <- do.call(
    whep::spatialize_country_n_to_crops,
    c(args, list(cell_polity = .nbs_cell_polity()))
  )
  new <- do.call(
    whep::spatialize_country_n_to_crops,
    c(args, list(cell_polity = interior))
  )

  testthat::expect_identical(
    dplyr::select(new, -"method_polity_split"),
    dplyr::select(old, -"method_polity_split")
  )
})

testthat::test_that("the polity total is invariant under the key swap", {
  # The control-case property: the cell weights are renormalised inside each
  # polity-crop-year, so a change of partition redistributes the national total
  # and cannot change it. Measured on a border fixture where the shares DO
  # move, so this is not passing on an unchanged input.
  args <- list(
    country_totals = .nbs_country_totals(),
    crop_shares = .nbs_crop_shares(),
    resolution = "grid",
    data = .nbs_grid_data(area_codes = c(10L, 20L))
  )
  old <- do.call(
    whep::spatialize_country_n_to_crops,
    c(args, list(cell_polity = .nbs_support_both(), split = "polity_frac"))
  )
  new <- do.call(
    whep::spatialize_country_n_to_crops,
    c(args, list(cell_polity = .nbs_support_both(), split = "land_area_ha"))
  )
  totals <- function(x) {
    x |>
      dplyr::summarise(n_t = sum(.data$n_t), .by = c("year", "area_code")) |>
      dplyr::arrange(.data$year, .data$area_code)
  }

  testthat::expect_equal(totals(new), totals(old))
  testthat::expect_false(isTRUE(all.equal(new$n_t, old$n_t)))
})

testthat::test_that("a border cell delivers to each polity only its own share", {
  # S-A6, the pig case: two polities share a cell and carry deliberately
  # incompatible national totals. Neither may receive any part of the other's.
  totals <- tibble::tribble(
    ~year, ~area_code, ~n_t,
    2010L, 10L, 100,
    2010L, 20L, 7
  )
  shares <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~area_share,
    2010L, 10L, 2511L, 1,
    2010L, 20L, 2511L, 1
  )
  result <- whep::spatialize_country_n_to_crops(
    country_totals = totals,
    crop_shares = shares,
    cell_polity = .nbs_support(),
    resolution = "grid",
    data = .nbs_grid_data(area_codes = c(10L, 20L))
  )
  by_polity <- result |>
    dplyr::summarise(n_t = sum(.data$n_t), .by = "area_code") |>
    dplyr::arrange(.data$area_code)

  testthat::expect_equal(by_polity$n_t, c(100, 7))
  # Polity 20 holds only the border cell, so all of its nitrogen lands there.
  testthat::expect_equal(
    sort(unique(result$lon[result$area_code == 20L])),
    0.25
  )
})

testthat::test_that("cell_frac is a partition of each cell's land", {
  frac <- whep:::.n_cell_frac(.nbs_support(), "land_area_ha")
  per_cell <- frac |>
    dplyr::summarise(total = sum(.data$cell_frac), .by = c("lon", "lat"))

  testthat::expect_equal(per_cell$total, rep(1, nrow(per_cell)))
  testthat::expect_equal(frac$cell_frac, c(0.75, 0.25, 1))
})

testthat::test_that("a duplicated area_code in a cell is refused, not folded", {
  # DA-23: `polity_area_crosswalk` folds Sudan and South Sudan onto 206. Folding
  # two polities' shares here would look exactly like a partition afterwards.
  folded <- dplyr::mutate(.nbs_support(), area_code = 10L)

  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      country_totals = .nbs_country_totals(),
      crop_shares = .nbs_crop_shares(),
      cell_polity = folded,
      resolution = "grid",
      data = .nbs_grid_data()
    ),
    "duplicated"
  )
})

testthat::test_that("an NA area_code is refused too", {
  unkeyed <- .nbs_support()
  unkeyed$area_code[2] <- NA_integer_

  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      country_totals = .nbs_country_totals(),
      crop_shares = .nbs_crop_shares(),
      cell_polity = unkeyed,
      resolution = "grid",
      data = .nbs_grid_data()
    ),
    "duplicated"
  )
})

testthat::test_that("the transitional key is used as supplied, not repaired", {
  # `polity_frac` is a partition of the cell by construction, so a support whose
  # fractions do not sum to 1 is broken and must lose weight VISIBLY. Silently
  # renormalising it here would repair a broken crosswalk behind shares that
  # then look complete -- and would make the transitional path stop reproducing
  # today's numbers, which DA-13 requires it to do.
  partial <- dplyr::mutate(.nbs_cell_polity(), polity_frac = c(0.5, 1))
  result <- whep::spatialize_country_n_to_crops(
    country_totals = .nbs_country_totals(),
    crop_shares = .nbs_crop_shares(),
    cell_polity = partial,
    resolution = "grid",
    data = .nbs_grid_data(area_codes = 10L)
  )
  wheat <- result$n_t[result$item_cbs_code == 2511L & result$lon == 0.25]
  alloc <- .nbs_alloc(partial, "polity_frac")
  whole <- .nbs_alloc(.nbs_cell_polity(), "polity_frac")

  # The allocation is built on the 0.5 as supplied; renormalised per cell it
  # would be the whole-cell allocation instead.
  testthat::expect_equal(wheat, 70 * .nbs_share(alloc, 10L, 15L, 0.25))
  testthat::expect_false(isTRUE(all.equal(
    .nbs_share(alloc, 10L, 15L, 0.25),
    .nbs_share(whole, 10L, 15L, 0.25)
  )))
})

testthat::test_that("a duplicated support row is refused under either key", {
  # The crop allocation the grid step shares with the soil carbon inputs is
  # built on the support, and that builder refuses a cell-polity given twice
  # (.carbon_check_support_key()), under the transitional key as well: a
  # doubled row would double the polity's share of the cell.
  duped <- dplyr::bind_rows(.nbs_cell_polity(), .nbs_cell_polity()[1, ])

  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      country_totals = .nbs_country_totals(),
      crop_shares = .nbs_crop_shares(),
      cell_polity = duped,
      resolution = "grid",
      split = "polity_frac",
      data = .nbs_grid_data()
    ),
    "one row per cell"
  )
})

testthat::test_that("an NA or negative land area aborts", {
  # The DA-13 shim's `coverage_status == "crosswalk_only"` rows carried NA in
  # every area column; C9 removed them, so the producer no longer emits any.
  # The support still arrives from the caller, and weighting an NA would delete
  # one polity's claim while the rest of the cell still looked like a complete
  # partition, so the refusal is asserted on a hand-made NA rather than retired
  # with the padding that used to produce one.
  padded <- .nbs_support()
  padded$land_area_ha[2] <- NA_real_
  negative <- .nbs_support()
  negative$land_area_ha[2] <- -1

  testthat::expect_error(
    whep:::.n_cell_frac(padded, "land_area_ha"),
    "finite and non-negative"
  )
  testthat::expect_error(
    whep:::.n_cell_frac(negative, "land_area_ha"),
    "finite and non-negative"
  )
})

testthat::test_that("a landless cell is named and dropped, and mass is kept", {
  landless <- .nbs_support()
  landless$land_area_ha[landless$lon == 0.75] <- 0

  warns <- new.env(parent = emptyenv())
  warns$msgs <- character()
  result <- withCallingHandlers(
    whep::spatialize_country_n_to_crops(
      country_totals = .nbs_country_totals(),
      crop_shares = .nbs_crop_shares(),
      cell_polity = landless,
      resolution = "grid",
      data = .nbs_grid_data(area_codes = c(10L, 20L))
    ),
    warning = function(w) {
      warns$msgs <- c(warns$msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  testthat::expect_true(any(grepl("land_area_ha", warns$msgs, fixed = TRUE)))
  testthat::expect_equal(sum(result$n_t), 100)
  testthat::expect_false(any(result$lon == 0.75))
})

testthat::test_that("the fallback reallocation carries the split stamp too", {
  result <- suppressWarnings(
    whep::spatialize_country_n_to_crops(
      country_totals = .nbs_country_totals(),
      crop_shares = .nbs_crop_shares_unmatched(),
      cell_polity = .nbs_support(),
      resolution = "grid",
      data = .nbs_grid_data_unmatched(area_codes = c(10L, 20L))
    )
  )
  barley <- result[result$item_cbs_code == 2513L, ]
  fallback <- .nbs_alloc(
    .nbs_support(),
    "land_area_ha",
    .nbs_grid_data_unmatched(area_codes = c(10L, 20L))
  )$fallback
  fallback <- fallback[fallback$area_code == 10L, ]

  testthat::expect_true(all(result$method_polity_split == "land_area_ha"))
  # The polity's cropland support built on the land share.
  testthat::expect_equal(
    barley$n_t[barley$lon == 0.25],
    30 * fallback$cropland_weight[fallback$lon == 0.25]
  )
  testthat::expect_equal(sum(result$n_t), 100)
})

# .n_crop_rate_shares (Coello rate-weighted, conserving crop shares) ----------

.nrs_primary_prod <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~unit, ~value,
    2010L, 10L, 2511L, "ha", 100, # wheat
    2010L, 10L, 2514L, "ha", 100, # maize
    2010L, 10L, 3000L, "ha", 500 # grassland (excluded)
  )
}
.nrs_coello_rates <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~kg_n_ha,
    2010L, 10L, 2511L, 150, # wheat: high rate
    2010L, 10L, 2514L, 50 # maize: low rate
  )
}

testthat::test_that(".n_crop_rate_shares conserves + differentiates", {
  res <- whep:::.n_crop_rate_shares(
    .nrs_primary_prod(),
    .nrs_coello_rates()
  )
  testthat::expect_equal(sum(res$area_share), 1)
  wheat <- res$area_share[res$item_cbs_code == 2511L]
  maize <- res$area_share[res$item_cbs_code == 2514L]
  testthat::expect_gt(wheat, maize) # equal area, higher rate -> higher share
  # wheat weight (rate 150 x 100 ha) over the two-crop weight sum is 0.75
  testthat::expect_equal(wheat, 0.75)
  testthat::expect_true(all(res$method_synthetic == "coello"))
  testthat::expect_false(any(res$item_cbs_code == 3000L)) # grass excluded
})

testthat::test_that(".n_crop_rate_shares falls back to area shares", {
  empty <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~kg_n_ha,
    2010L, 88L, 2511L, 150 # no coverage for area 10
  )
  res <- whep:::.n_crop_rate_shares(.nrs_primary_prod(), empty)
  testthat::expect_equal(sum(res$area_share), 1)
  testthat::expect_equal(res$area_share[res$item_cbs_code == 2511L], 0.5)
  testthat::expect_true(all(res$method_synthetic == "area_share"))
})

# .n_synthetic_crop_shares (method dispatcher) --------------------------------

testthat::test_that(".n_synthetic_crop_shares dispatches on method", {
  coello <- whep:::.n_synthetic_crop_shares(
    .nrs_primary_prod(),
    "coello",
    .nrs_coello_rates()
  )
  testthat::expect_equal(
    coello$area_share[coello$item_cbs_code == 2511L],
    0.75
  )
  testthat::expect_true(all(coello$method_synthetic == "coello"))

  area <- whep:::.n_synthetic_crop_shares(
    .nrs_primary_prod(),
    "area_share"
  )
  testthat::expect_equal(
    area$area_share[area$item_cbs_code == 2511L],
    0.5
  )
  testthat::expect_true(all(area$method_synthetic == "area_share"))
})

testthat::test_that(".n_synthetic_crop_shares rejects bad method", {
  testthat::expect_error(
    whep:::.n_synthetic_crop_shares(.nrs_primary_prod(), "smil"),
    "method"
  )
})

testthat::test_that("a country-year with no positive rate falls back cleanly", {
  primary_prod <- tibble::tribble(
    ~year,
    ~area_code,
    ~item_cbs_code,
    ~unit,
    ~value,
    2010L,
    10L,
    2511L,
    "ha",
    100,
    2010L,
    20L,
    2511L,
    "ha",
    50
  )
  # Polity 20's only Coello rate is zero, so it is not "covered" and takes the
  # harvested-area branch. Shares stay finite and the basis is stamped, rather
  # than the country-year emitting a NaN share.
  rates <- tibble::tribble(
    ~year,
    ~area_code,
    ~item_cbs_code,
    ~kg_n_ha,
    2010L,
    10L,
    2511L,
    80,
    2010L,
    20L,
    2511L,
    0
  )
  shares <- whep:::.n_synthetic_crop_shares(primary_prod, "coello", rates)
  testthat::expect_true(all(is.finite(shares$area_share)))
  testthat::expect_equal(
    shares$method_synthetic[shares$area_code == 10L],
    "coello"
  )
  testthat::expect_equal(
    shares$method_synthetic[shares$area_code == 20L],
    "area_share"
  )
})

# The abort that reports an ambiguous crosswalk used to lose its own message:
# the plural marker sits ahead of the INTEGER code vector with nothing numeric
# before it, so cli read the quantity off the vector and died on
# "length(object) == 1 is not TRUE" -- hiding which codes were at fault, exactly
# when someone needs them. Same class as #618; see #621.
testthat::test_that("an ambiguous crosswalk names the offending area codes", {
  testthat::local_mocked_bindings(
    .polity_crosswalk = function() {
      tibble::tribble(
        ~area_code, ~polity_area_code,
        41L, 41L,
        41L, 214L,
        96L, 96L,
        96L, 344L
      )
    }
  )

  testthat::expect_error(.cell_polity_bucket_lookup(), "Ambiguous area code")
  testthat::expect_error(.cell_polity_bucket_lookup(), "41")
})

# ---- polity_validity (#675) -------------------------------------------

# The same fixtures re-keyed onto area 277 (South Sudan, SSD-2011-2025),
# whose polity postdates the fixture's 2010 year.
.nbs_out_of_span_totals <- function() {
  dplyr::mutate(.nbs_country_totals(), area_code = 277L)
}

.nbs_out_of_span_shares <- function() {
  dplyr::mutate(.nbs_crop_shares(), area_code = 277L)
}

testthat::test_that("polity_crop resolution names an anachronistic polity", {
  testthat::expect_warning(
    result <- whep::spatialize_country_n_to_crops(
      country_totals = .nbs_out_of_span_totals(),
      crop_shares = .nbs_out_of_span_shares(),
      cell_polity = NULL,
      resolution = "polity_crop"
    ),
    "did not exist in that row's year"
  )

  # "keep" is the default: every row and the whole 100 t survive.
  testthat::expect_equal(sum(result$n_t), 100)
})

testthat::test_that("spatialize_country_n_to_crops honours drop and flag", {
  testthat::expect_warning(
    dropped <- whep::spatialize_country_n_to_crops(
      country_totals = .nbs_out_of_span_totals(),
      crop_shares = .nbs_out_of_span_shares(),
      cell_polity = NULL,
      resolution = "polity_crop",
      polity_validity = "drop"
    )
  )
  testthat::expect_warning(
    flagged <- whep::spatialize_country_n_to_crops(
      country_totals = .nbs_out_of_span_totals(),
      crop_shares = .nbs_out_of_span_shares(),
      cell_polity = NULL,
      resolution = "polity_crop",
      polity_validity = "flag"
    )
  )

  testthat::expect_equal(nrow(dropped), 0L)
  testthat::expect_true(all(flagged$reporting_polity_out_of_span))
})

testthat::test_that("grid resolution reports validity too", {
  cell_polity <- dplyr::mutate(.nbs_cell_polity(), area_code = 277L)

  testthat::expect_warning(
    result <- whep::spatialize_country_n_to_crops(
      country_totals = .nbs_out_of_span_totals(),
      crop_shares = .nbs_out_of_span_shares(),
      cell_polity = cell_polity,
      resolution = "grid",
      data = .nbs_grid_data(area_codes = 277L)
    ),
    "did not exist in that row's year"
  )

  testthat::expect_equal(sum(result$n_t), 100)
})

testthat::test_that("an in-span key reports nothing", {
  testthat::expect_no_warning(
    whep::spatialize_country_n_to_crops(
      country_totals = .nbs_country_totals(),
      crop_shares = .nbs_crop_shares(),
      cell_polity = NULL,
      resolution = "polity_crop"
    )
  )
})

# .n_drop_uncelled_fertilizer (whep#1196) -------------------------------------

.uncelled_fixture <- function() {
  tibble::tribble(
    ~Element, ~Item, ~Year, ~`Area Code`, ~Value,
    # USSR: a union code with crop production but no grid cell.
    "Agricultural Use", "Nutrient nitrogen N (total)", 1990L, 228L, 800,
    "Agricultural Use", "Nutrient phosphate P2O5 (total)", 1990L, 228L, 50,
    # Australia: supported.
    "Agricultural Use", "Nutrient nitrogen N (total)", 1990L, 10L, 200,
    # Sudan + South Sudan re-key onto bucket 206; both raw codes must go.
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 276L, 90,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 277L, 10,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 10L, 900,
    # Zero fertiliser needs no cell, so it is neither dropped nor recorded.
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 22L, 0
  )
}

.uncelled_supported <- function() {
  tibble::tribble(
    ~year, ~area_code,
    1990L, 10L,
    2015L, 10L
  )
}

testthat::test_that("dropped fertiliser is returned, per year and code", {
  out <- whep:::.n_drop_uncelled_fertilizer(
    .uncelled_fixture(),
    .uncelled_supported()
  )
  removed <- out$removed

  testthat::expect_equal(removed$year, c(1990L, 2015L, 2015L))
  testthat::expect_equal(removed$area_code, c(228L, 276L, 277L))
  testthat::expect_equal(removed$synthetic_n_t, c(800, 90, 10))
  testthat::expect_equal(removed$global_synthetic_n_t, c(1000, 1000, 1000))
  testthat::expect_equal(removed$share_of_global, c(0.8, 0.09, 0.01))
  testthat::expect_true(all(removed$method_unsupported_fertilizer == "drop"))

  # Every raw row of a dropped polity goes, including the phosphate row and
  # both raw codes behind bucket 206.
  testthat::expect_setequal(
    unique(out$fertilizer[["Area Code"]]),
    c(10L, 22L)
  )
  # Mass balance: what is kept plus what is recorded is what came in.
  kept <- whep:::.synthetic_n_country(out$fertilizer)
  testthat::expect_equal(
    sum(kept$synthetic_n_t) + sum(removed$synthetic_n_t),
    sum(whep:::.synthetic_n_country(.uncelled_fixture())$synthetic_n_t)
  )
})

testthat::test_that("abort refuses unsupported fertiliser, naming it", {
  testthat::expect_error(
    whep:::.n_drop_uncelled_fertilizer(
      .uncelled_fixture(),
      .uncelled_supported(),
      action = "abort"
    ),
    class = "whep_uncelled_fertilizer"
  )
  testthat::expect_error(
    whep:::.n_drop_uncelled_fertilizer(
      .uncelled_fixture(),
      .uncelled_supported(),
      action = "abort"
    ),
    "80%"
  )
})

testthat::test_that("fully supported fertiliser passes through unchanged", {
  fertilizer <- dplyr::filter(
    .uncelled_fixture(),
    `Area Code` %in% c(10L, 22L)
  )
  purrr::walk(c("drop", "abort"), \(action) {
    out <- whep:::.n_drop_uncelled_fertilizer(
      fertilizer,
      .uncelled_supported(),
      action = action
    )
    testthat::expect_identical(out$fertilizer, fertilizer)
    testthat::expect_equal(nrow(out$removed), 0L)
    testthat::expect_named(
      out$removed,
      c(
        "year",
        "area_code",
        "synthetic_n_t",
        "global_synthetic_n_t",
        "share_of_global",
        "method_unsupported_fertilizer"
      )
    )
  })
})

testthat::test_that("an unknown action is rejected", {
  testthat::expect_error(
    whep:::.n_drop_uncelled_fertilizer(
      .uncelled_fixture(),
      .uncelled_supported(),
      action = "keep"
    ),
    class = "rlang_error"
  )
})

# Grid inputs: pin by default, env var as an override (whep#1475) ------------

# The type cropland and gridded pasture are WHEP-built
# (prepare_spatialize_all.R), so the land support reads the same pins
# run_spatialize() and the soil carbon chain read. Before whep#1475 it read
# only the env vars, so a pin bump never reached the gridded N balance. The
# pins are mocked: the suite stays offline.

.nbs_unset_grid_env <- function(env = parent.frame()) {
  withr::local_envvar(
    WHEP_TYPE_CROPLAND_PATH = "",
    WHEP_GRIDDED_PASTURE_PATH = "",
    PINS_CACHE_DIR = withr::local_tempdir(.local_envir = env),
    .local_envir = env
  )
}

testthat::test_that("grid inputs are read from the pins by default", {
  .nbs_unset_grid_env()
  asked <- character()
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) {
      asked <<- c(asked, file_alias)
      .nbs_type_cropland()
    },
    .package = "whep"
  )

  result <- whep:::.n_read_grid_input("type_cropland", 2010L)

  testthat::expect_identical(asked, "spatialize-type-cropland")
  testthat::expect_equal(
    tibble::as_tibble(result),
    .nbs_type_cropland(),
    ignore_attr = TRUE
  )
})

testthat::test_that("the grid input aliases are frozen in whep_inputs", {
  aliases <- whep:::.spatial_input_aliases()[
    names(whep:::.n_grid_input_env_vars())
  ]
  testthat::expect_true(all(aliases %in% whep::whep_inputs$alias))
})

testthat::test_that("a grid input env var override wins over the pin", {
  .nbs_unset_grid_env()
  path <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(.nbs_type_cropland(), path)
  withr::local_envvar(WHEP_TYPE_CROPLAND_PATH = path)
  asked <- character()
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) {
      asked <<- c(asked, file_alias)
      .nbs_type_cropland()
    },
    .package = "whep"
  )

  testthat::expect_warning(
    result <- whep:::.n_read_grid_input("type_cropland", 2010L),
    class = "whep_override_surface_active"
  )

  testthat::expect_length(asked, 0L)
  testthat::expect_equal(sum(result$type_ha), sum(.nbs_type_cropland()$type_ha))
  testthat::expect_identical(
    attr(result, "whep_surface_source"),
    paste0("override:", path)
  )
})

testthat::test_that("grid inputs stamp pin and override provenance (#1539)", {
  .nbs_unset_grid_env()
  pasture <- tibble::tribble(
    ~lon, ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    0.25, 50.25, 2010L, 400,         100
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) {
      if (file_alias == "spatialize-type-cropland") {
        .nbs_type_cropland()
      } else {
        pasture
      }
    },
    .package = "whep"
  )

  tc_ver <- whep::whep_inputs$version[
    whep::whep_inputs$alias == "spatialize-type-cropland"
  ]
  gp_ver <- whep::whep_inputs$version[
    whep::whep_inputs$alias == "spatialize-gridded-pasture"
  ]

  tc_pin <- testthat::expect_no_warning(
    whep:::.n_read_grid_input("type_cropland", 2010L)
  )
  gp_pin <- testthat::expect_no_warning(
    whep:::.n_read_grid_input("gridded_pasture", 2010L)
  )
  testthat::expect_identical(
    attr(tc_pin, "whep_surface_source"),
    paste0("pin:spatialize-type-cropland@", tc_ver)
  )
  testthat::expect_identical(
    attr(gp_pin, "whep_surface_source"),
    paste0("pin:spatialize-gridded-pasture@", gp_ver)
  )

  gp_path <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(pasture, gp_path)
  withr::local_envvar(WHEP_GRIDDED_PASTURE_PATH = gp_path)
  w <- testthat::expect_warning(
    gp_override <- whep:::.n_read_grid_input("gridded_pasture", 2010L),
    class = "whep_override_surface_active"
  )
  testthat::expect_match(conditionMessage(w), "WHEP_GRIDDED_PASTURE_PATH")
  testthat::expect_identical(w$env_var, "WHEP_GRIDDED_PASTURE_PATH")
  testthat::expect_identical(w$path, gp_path)
  testthat::expect_identical(
    attr(gp_override, "whep_surface_source"),
    paste0("override:", gp_path)
  )
  testthat::expect_equal(gp_override$pasture_ha, pasture$pasture_ha)

  # Versionless registry fallback stamps pin:<alias> without "@".
  testthat::with_mocked_bindings(
    {
      tc_nover <- whep:::.n_read_grid_input("type_cropland", 2010L)
      testthat::expect_identical(
        attr(tc_nover, "whep_surface_source"),
        "pin:spatialize-type-cropland"
      )
    },
    .whep_registry = function() {
      tibble::tibble(
        alias = "spatialize-type-cropland",
        version = NA_character_
      )
    },
    .package = "whep"
  )

  # Unknown grid input aborts cleanly.
  testthat::expect_error(
    whep:::.n_read_grid_input("unknown_surface", 2010L),
    class = "rlang_error"
  )
})

testthat::test_that("grid override warns on vocabulary drift offline (#1539)", {
  .nbs_unset_grid_env()
  override_tc <- tibble::tribble(
    ~lon, ~lat,  ~year, ~luh2_type,    ~type_ha,
    0.25, 50.25, 2010L, "c3ann",       600,
    0.25, 50.25, 2010L, "legacy_crop", 400
  )
  path <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(override_tc, path)
  withr::local_envvar(WHEP_TYPE_CROPLAND_PATH = path)

  # 1. Explicit reference vocabulary triggers both active and drift warnings.
  warns <- list()
  out <- withCallingHandlers(
    whep:::.n_read_grid_input(
      "type_cropland",
      2010L,
      reference_items = c("c3ann", "c4ann", "c3per", "c4per", "c3nfx")
    ),
    warning = function(w) {
      warns <<- c(warns, list(w))
      invokeRestart("muffleWarning")
    }
  )
  classes <- unlist(lapply(warns, class))
  testthat::expect_true("whep_override_surface_active" %in% classes)
  testthat::expect_true("whep_override_vocab_drift" %in% classes)
  drift <- Filter(\(w) inherits(w, "whep_override_vocab_drift"), warns)[[1L]]
  testthat::expect_setequal(
    drift$missing,
    c("c4ann", "c3per", "c4per", "c3nfx")
  )
  testthat::expect_identical(drift$extra, "legacy_crop")
  testthat::expect_match(conditionMessage(drift), "c3nfx")
  testthat::expect_match(conditionMessage(drift), "legacy_crop")
  testthat::expect_identical(
    attr(out, "whep_surface_source"),
    paste0("override:", path)
  )

  # 2. Offline cached pin parquet triggers drift without reference_items.
  cached_tc <- tibble::tribble(
    ~lon, ~lat,  ~year, ~luh2_type, ~type_ha,
    0.25, 50.25, 2010L, "c3ann",    500,
    0.25, 50.25, 2010L, "c4ann",    300,
    0.25, 50.25, 2010L, "c3nfx",    200
  )
  cached_path <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(cached_tc, cached_path)
  testthat::local_mocked_bindings(
    .n_cached_pin_parquet = function(...) cached_path,
    .package = "whep"
  )
  warns_cache <- list()
  withCallingHandlers(
    whep:::.n_read_grid_input("type_cropland", 2010L),
    warning = function(w) {
      warns_cache <<- c(warns_cache, list(w))
      invokeRestart("muffleWarning")
    }
  )
  drift_cache <- Filter(
    \(w) inherits(w, "whep_override_vocab_drift"),
    warns_cache
  )[[1L]]
  testthat::expect_setequal(drift_cache$missing, c("c4ann", "c3nfx"))
  testthat::expect_identical(drift_cache$extra, "legacy_crop")

  # 3. Exact matching vocabulary emits active warning only, no drift warning.
  warns_match <- list()
  withCallingHandlers(
    whep:::.n_read_grid_input(
      "type_cropland",
      2010L,
      reference_items = c("c3ann", "legacy_crop")
    ),
    warning = function(w) {
      warns_match <<- c(warns_match, list(w))
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_length(
    Filter(\(w) inherits(w, "whep_override_vocab_drift"), warns_match),
    0L
  )
  testthat::expect_length(
    Filter(\(w) inherits(w, "whep_override_surface_active"), warns_match),
    1L
  )
})

testthat::test_that("override vocab drift names #1539 barley/coconut/fodder/flax mismatch", {
  # Reproduces whep#1539: stale crop_patterns lacked barley (44), coconut (248),
  # fodder (636, 639), flax (772) and 310/446/776, while carrying extra 249,
  # 333, 773, 777 and 778 absent from the pin.
  pin_items <- c(15L, 44L, 248L, 310L, 446L, 636L, 639L, 772L, 776L)
  stale_override <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    item_prod_code = c(15L, 249L, 333L, 773L, 777L, 778L),
    harvest_fraction = 0.1
  )
  w <- testthat::expect_warning(
    whep:::.n_check_override_vocab(
      override = stale_override,
      reference_items = pin_items,
      vocab_col = "item_prod_code",
      env_var = "WHEP_CROP_PATTERNS_PATH",
      path = "/tmp/stale_crop_patterns.parquet",
      alias = "spatialize-crop-patterns"
    ),
    class = "whep_override_vocab_drift"
  )
  testthat::expect_identical(
    w$missing,
    c("44", "248", "310", "446", "636", "639", "772", "776")
  )
  testthat::expect_identical(
    w$extra,
    c("249", "333", "773", "777", "778")
  )
  msg <- conditionMessage(w)
  for (code in c("44", "248", "636", "639", "772", "249")) {
    testthat::expect_match(msg, code)
  }
})

testthat::test_that("an unreachable grid pin names the pin and the override", {
  .nbs_unset_grid_env()
  testthat::local_mocked_bindings(
    whep_read_file = function(...) cli::cli_abort("board is down"),
    .package = "whep"
  )

  testthat::expect_error(
    whep:::.n_read_grid_input("type_cropland", 2010L),
    "WHEP_TYPE_CROPLAND_PATH"
  )
})

# -- Polity-native (polity_code, year) N spatialization ----------------------

testthat::test_that("spatialize_country_n_to_crops conserves N natively on polity_code", {
  totals <- tibble::tribble(
    ~year, ~polity_code,    ~n_t,
    2010L, "AAA-1900-2025",  100,
    2010L, "BBB-1900-2025",  200
  )
  shares <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~area_share,
    2010L, "AAA-1900-2025",          2511L,         0.6,
    2010L, "AAA-1900-2025",          2513L,         0.4,
    2010L, "BBB-1900-2025",          2511L,         1.0
  )
  cell_polity <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_ha, ~land_area_ha,
    0.25, 50.25, "AAA-1900-2025",          3000,          1200,
    0.25, 50.25, "BBB-1900-2025",          3000,          1800,
    0.75, 50.25, "AAA-1900-2025",          3000,          3000
  )
  # 1. polity_crop resolution: no area_code, exact conservation
  pc <- whep::spatialize_country_n_to_crops(
    totals,
    shares,
    cell_polity = NULL,
    resolution = "polity_crop"
  )
  testthat::expect_false("area_code" %in% names(pc))
  testthat::expect_setequal(pc$polity_code, c("AAA-1900-2025", "BBB-1900-2025"))
  pc_sums <- dplyr::summarise(
    pc,
    n_t = sum(.data$n_t),
    .by = c("year", "polity_code")
  ) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(pc_sums$n_t, c(100, 200))

  # 2. grid resolution with polity-keyed crop_allocation (matched + fallback)
  allocation <- list(
    weights = tibble::tribble(
      ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha, ~area_weight,
      0.25, 50.25, "AAA-1900-2025",              15L, 2010L,           300,          0.3,
      0.75, 50.25, "AAA-1900-2025",              15L, 2010L,           700,          0.7,
      0.25, 50.25, "BBB-1900-2025",              15L, 2010L,           500,          1.0
    ),
    fallback = tibble::tribble(
      ~lon,  ~lat,  ~polity_code,    ~year, ~cropland_weight,
      0.25, 50.25, "AAA-1900-2025", 2010L,              0.25,
      0.75, 50.25, "AAA-1900-2025", 2010L,              0.75,
      0.25, 50.25, "BBB-1900-2025", 2010L,              1.00
    ),
    share = "land_area_ha"
  )
  # Item 2513 (Barley) is absent from weights -> falls back to cropland_weight
  testthat::expect_warning(
    grid_out <- whep::spatialize_country_n_to_crops(
      totals,
      shares,
      cell_polity,
      resolution = "grid",
      data = list(crop_allocation = allocation)
    ),
    "2513"
  )
  testthat::expect_false("area_code" %in% names(grid_out))
  testthat::expect_identical(
    unique(grid_out$method_polity_split),
    "land_area_ha"
  )
  by_polity <- dplyr::summarise(
    grid_out,
    n_t = sum(.data$n_t),
    .by = c("year", "polity_code")
  ) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(by_polity$n_t, c(100, 200))
  testthat::expect_equal(sum(grid_out$n_t), sum(totals$n_t))

  # 3. grid resolution from polity-keyed gridded_crops directly
  gridded_crops <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, "AAA-1900-2025",              15L, 2010L,         300,             0,
    0.75, 50.25, "AAA-1900-2025",              15L, 2010L,         700,             0,
    0.25, 50.25, "AAA-1900-2025",              44L, 2010L,         200,             0,
    0.75, 50.25, "AAA-1900-2025",              44L, 2010L,         200,             0,
    0.25, 50.25, "BBB-1900-2025",              15L, 2010L,         500,             0
  )
  from_crops <- whep::spatialize_country_n_to_crops(
    totals,
    shares,
    cell_polity,
    resolution = "grid",
    data = list(gridded_crops = gridded_crops)
  )
  testthat::expect_false("area_code" %in% names(from_crops))
  testthat::expect_equal(sum(from_crops$n_t), sum(totals$n_t))

  # 4. Failure branches: mixed inputs, legacy crop_allocation, missing data
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      totals,
      dplyr::rename(shares, area_code = "polity_code"),
      cell_polity,
      resolution = "polity_crop"
    ),
    class = "whep_crop_allocation_identity"
  )
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      totals,
      shares,
      cell_polity,
      resolution = "grid",
      data = list()
    ),
    class = "whep_crop_allocation_identity"
  )
  legacy_alloc <- list(
    weights = dplyr::transmute(
      allocation$weights,
      lon,
      lat,
      area_code = 10L,
      item_prod_code,
      year,
      crop_area_ha,
      area_weight = c(0.2, 0.5, 0.3)
    ),
    fallback = dplyr::transmute(
      allocation$fallback,
      lon,
      lat,
      area_code = 10L,
      year,
      cropland_weight = c(0.2, 0.5, 0.3)
    )
  )
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      totals,
      shares,
      cell_polity,
      resolution = "grid",
      data = list(crop_allocation = legacy_alloc)
    ),
    class = "whep_crop_allocation_identity"
  )
})

testthat::test_that("crop-share helpers run purely on polity_code with exact parity", {
  prod_legacy <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~unit, ~value,
    2010L, 10L,        2511L,          "ha",  100,
    2010L, 10L,        2514L,          "ha",  100,
    2010L, 10L,        3000L,          "ha",  500,
    2010L, 20L,        2511L,          "ha",   60,
    2010L, 20L,        2514L,          "ha",   40
  )
  code_to_polity <- c("10" = "AUS-1901-2025", "20" = "BWA-1966-2025")
  prod_polity <- prod_legacy |>
    dplyr::mutate(
      polity_code = unname(code_to_polity[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
  rates_legacy <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~kg_n_ha,
    2010L, 10L,        2511L,          150,
    2010L, 10L,        2514L,           50,
    2010L, 20L,        2511L,            0
  )
  rates_polity <- rates_legacy |>
    dplyr::mutate(
      polity_code = unname(code_to_polity[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")

  # 1. Harvested-area shares: pure polity_code, conservation, exact parity
  area_pol <- whep:::.n_crop_area_shares(prod_polity)
  area_leg <- whep:::.n_crop_area_shares(prod_legacy)
  testthat::expect_false("area_code" %in% names(area_pol))
  testthat::expect_false("polity_code" %in% names(area_leg))
  area_sums <- dplyr::summarise(
    area_pol,
    total = sum(.data$area_share),
    .by = c("year", "polity_code")
  )
  testthat::expect_equal(area_sums$total, c(1, 1))
  testthat::expect_equal(
    dplyr::arrange(area_pol, .data$polity_code, .data$item_cbs_code)$area_share,
    dplyr::arrange(area_leg, .data$area_code, .data$item_cbs_code)$area_share
  )

  # 2. Coello rate shares: pure polity_code rates AND legacy coello_rates parity
  rate_pol <- whep:::.n_synthetic_crop_shares(
    prod_polity,
    "coello",
    rates_polity
  )
  rate_mixed <- whep:::.n_synthetic_crop_shares(
    prod_polity,
    "coello",
    rates_legacy
  )
  rate_leg <- whep:::.n_synthetic_crop_shares(
    prod_legacy,
    "coello",
    rates_legacy
  )
  testthat::expect_false("area_code" %in% names(rate_pol))
  testthat::expect_false("area_code" %in% names(rate_mixed))
  testthat::expect_identical(rate_pol, rate_mixed)
  rate_sums <- dplyr::summarise(
    rate_pol,
    total = sum(.data$area_share),
    .by = c("year", "polity_code")
  )
  testthat::expect_equal(rate_sums$total, c(1, 1))
  testthat::expect_equal(
    dplyr::arrange(rate_pol, .data$polity_code, .data$item_cbs_code)$area_share,
    dplyr::arrange(rate_leg, .data$area_code, .data$item_cbs_code)$area_share
  )
  testthat::expect_identical(
    dplyr::arrange(
      rate_pol,
      .data$polity_code,
      .data$item_cbs_code
    )$method_synthetic,
    dplyr::arrange(
      rate_leg,
      .data$area_code,
      .data$item_cbs_code
    )$method_synthetic
  )

  # 3. method = "area_share" dispatcher on pure polity_code
  disp_pol <- whep:::.n_synthetic_crop_shares(prod_polity, "area_share")
  testthat::expect_false("area_code" %in% names(disp_pol))
  testthat::expect_true(all(disp_pol$method_synthetic == "area_share"))
  testthat::expect_equal(disp_pol$area_share, area_pol$area_share)
})

testthat::test_that("spatialize_country_n_to_crops matches legacy area_code exactly", {
  code_to_polity <- c("10" = "AUS-1901-2025", "20" = "BWA-1966-2025")
  to_polity <- function(df) {
    df |>
      dplyr::mutate(
        polity_code = unname(code_to_polity[as.character(.data$area_code)])
      ) |>
      dplyr::select(-"area_code")
  }
  totals_leg <- tibble::tribble(
    ~year, ~area_code, ~n_t,
    2010L, 10L,        100,
    2010L, 20L,         40
  )
  shares_leg <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~area_share,
    2010L, 10L,        2511L,          0.7,
    2010L, 10L,        2513L,          0.3,
    2010L, 20L,        2511L,          1.0
  )
  cell_leg <- .nbs_support()
  alloc_leg <- list(
    weights = tibble::tribble(
      ~lon,  ~lat,  ~area_code, ~item_prod_code, ~year, ~crop_area_ha, ~area_weight,
      0.25, 50.25,        10L,             15L, 2010L,           300,          0.3,
      0.75, 50.25,        10L,             15L, 2010L,           700,          0.7,
      0.25, 50.25,        20L,             15L, 2010L,           200,          1.0
    ),
    fallback = tibble::tribble(
      ~lon,  ~lat,  ~area_code, ~year, ~cropland_weight,
      0.25, 50.25,        10L, 2010L,              0.4,
      0.75, 50.25,        10L, 2010L,              0.6,
      0.25, 50.25,        20L, 2010L,              1.0
    ),
    share = "land_area_ha"
  )
  alloc_pol <- list(
    weights = to_polity(alloc_leg$weights),
    fallback = to_polity(alloc_leg$fallback),
    share = "land_area_ha"
  )

  # polity_crop parity
  pc_leg <- whep::spatialize_country_n_to_crops(
    totals_leg,
    shares_leg,
    cell_polity = NULL,
    resolution = "polity_crop"
  )
  pc_pol <- whep::spatialize_country_n_to_crops(
    to_polity(totals_leg),
    to_polity(shares_leg),
    cell_polity = NULL,
    resolution = "polity_crop"
  )
  testthat::expect_false("area_code" %in% names(pc_pol))
  testthat::expect_equal(
    dplyr::arrange(pc_pol, .data$polity_code, .data$item_cbs_code)$n_t,
    dplyr::arrange(pc_leg, .data$area_code, .data$item_cbs_code)$n_t
  )

  # grid parity (matched + unmatched cropland fallback)
  grid_leg <- suppressWarnings(whep::spatialize_country_n_to_crops(
    totals_leg,
    shares_leg,
    cell_leg,
    resolution = "grid",
    data = list(crop_allocation = alloc_leg)
  ))
  grid_pol <- suppressWarnings(whep::spatialize_country_n_to_crops(
    to_polity(totals_leg),
    to_polity(shares_leg),
    to_polity(cell_leg),
    resolution = "grid",
    data = list(crop_allocation = alloc_pol)
  ))
  testthat::expect_false("area_code" %in% names(grid_pol))
  testthat::expect_equal(sum(grid_pol$n_t), sum(totals_leg$n_t))
  ord_pol <- dplyr::arrange(
    grid_pol,
    .data$polity_code,
    .data$item_cbs_code,
    .data$lon,
    .data$lat
  )
  ord_leg <- dplyr::arrange(
    grid_leg,
    .data$area_code,
    .data$item_cbs_code,
    .data$lon,
    .data$lat
  )
  testthat::expect_equal(ord_pol$n_t, ord_leg$n_t)
  testthat::expect_identical(ord_pol$lon, ord_leg$lon)
  testthat::expect_identical(
    ord_pol$method_polity_split,
    ord_leg$method_polity_split
  )

  # Component coverage audit on pure polity_code primary_prod
  primary_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value,
    2010L, "AUS-1901-2025",             15L,          2511L,  "ha",    500,
    2010L, "AUS-1901-2025",             44L,          2513L,  "ha",    200,
    2010L, "BWA-1966-2025",             15L,          2511L,  "ha",    200
  )
  audited <- suppressWarnings(whep::spatialize_country_n_to_crops(
    to_polity(totals_leg),
    to_polity(shares_leg),
    to_polity(cell_leg),
    resolution = "grid",
    data = list(crop_allocation = alloc_pol, primary_prod = primary_pol)
  ))
  testthat::expect_true(all(
    audited$method_crop_components == "checked_with_fallback"
  ))
  testthat::expect_equal(sum(audited$n_t), sum(totals_leg$n_t))
})

testthat::test_that(".n_cropland_cell_weights runs purely on polity_code with parity", {
  code_to_polity <- c("10" = "AUS-1901-2025", "20" = "BWA-1966-2025")
  cropland_ha <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~type_ha,
    0.25, 50.25, 2010L,     1200,
    0.75, 50.25, 2010L,     1000
  )
  cell_leg <- whep:::.n_cell_frac(.nbs_support(), "land_area_ha")
  cell_pol <- cell_leg |>
    dplyr::mutate(
      polity_code = unname(code_to_polity[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")

  w_pol <- whep:::.n_cropland_cell_weights(cropland_ha, cell_pol)
  w_leg <- whep:::.n_cropland_cell_weights(cropland_ha, cell_leg)
  testthat::expect_false("area_code" %in% names(w_pol))
  sums <- dplyr::summarise(
    w_pol,
    total = sum(.data$cropland_share),
    .by = c("year", "polity_code")
  )
  testthat::expect_equal(sums$total, c(1, 1))
  testthat::expect_equal(
    dplyr::arrange(w_pol, .data$polity_code, .data$lon)$cropland_share,
    dplyr::arrange(w_leg, .data$area_code, .data$lon)$cropland_share
  )
})

testthat::test_that(".n_drop_uncelled_fertilizer runs purely on polity_code with parity", {
  fert_pol <- tibble::tribble(
    ~Element,           ~Item,                          ~Year, ~polity_code,    ~Value,
    "Agricultural Use", "Nutrient nitrogen N (total)",  1990L, "F228-1945-1991",  800,
    "Agricultural Use", "Nutrient phosphate P2O5 (total)", 1990L, "F228-1945-1991", 50,
    "Agricultural Use", "Nutrient nitrogen N (total)",  1990L, "AUS-1901-2025",   200,
    "Agricultural Use", "Nutrient nitrogen N (total)",  2015L, "SDN-2011-2025",    90,
    "Agricultural Use", "Nutrient nitrogen N (total)",  2015L, "SSD-2011-2025",    10,
    "Agricultural Use", "Nutrient nitrogen N (total)",  2015L, "AUS-1901-2025",   900,
    "Agricultural Use", "Nutrient nitrogen N (total)",  2015L, "ABW-1986-2025",     0
  )
  sup_pol <- tibble::tribble(
    ~year, ~polity_code,
    1990L, "AUS-1901-2025",
    2015L, "AUS-1901-2025"
  )

  out_pol <- whep:::.n_drop_uncelled_fertilizer(fert_pol, sup_pol)
  out_leg <- whep:::.n_drop_uncelled_fertilizer(
    .uncelled_fixture(),
    .uncelled_supported()
  )
  testthat::expect_false("area_code" %in% names(out_pol$removed))
  testthat::expect_false("area_code" %in% names(out_pol$fertilizer))
  testthat::expect_equal(out_pol$removed$year, out_leg$removed$year)
  testthat::expect_equal(
    out_pol$removed$synthetic_n_t,
    out_leg$removed$synthetic_n_t
  )
  testthat::expect_equal(
    out_pol$removed$share_of_global,
    out_leg$removed$share_of_global
  )
  testthat::expect_setequal(
    unique(out_pol$fertilizer$polity_code),
    c("AUS-1901-2025", "ABW-1986-2025")
  )
  kept <- whep:::.synthetic_n_polity(out_pol$fertilizer)
  testthat::expect_equal(
    sum(kept$synthetic_n_t) + sum(out_pol$removed$synthetic_n_t),
    sum(whep:::.synthetic_n_polity(fert_pol)$synthetic_n_t)
  )

  # Raw FAOSTAT fertilizer paired with polity_code-keyed supported
  out_mixed <- whep:::.n_drop_uncelled_fertilizer(.uncelled_fixture(), sup_pol)
  testthat::expect_false("area_code" %in% names(out_mixed$removed))
  testthat::expect_equal(
    out_mixed$removed$synthetic_n_t,
    out_leg$removed$synthetic_n_t
  )
  testthat::expect_setequal(
    unique(out_mixed$fertilizer[["Area Code"]]),
    c(10L, 22L)
  )

  # Abort branch names Polity codes
  testthat::expect_error(
    whep:::.n_drop_uncelled_fertilizer(fert_pol, sup_pol, action = "abort"),
    class = "whep_uncelled_fertilizer"
  )
  testthat::expect_error(
    whep:::.n_drop_uncelled_fertilizer(fert_pol, sup_pol, action = "abort"),
    "Polity codes"
  )
})

testthat::test_that(".n_cell_frac and .n_allocation_support run purely on polity_code", {
  sup_pol <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~land_area_ha, ~cell_area_ha,
    0.25, 50.25, "AUS-1901-2025",          1800,          3000,
    0.25, 50.25, "BWA-1966-2025",           600,          3000,
    0.75, 50.25, "AUS-1901-2025",          2000,          3000
  )
  frac <- whep:::.n_cell_frac(sup_pol, "land_area_ha")
  alloc_sup <- whep:::.n_allocation_support(frac)
  testthat::expect_false("area_code" %in% names(alloc_sup))
  testthat::expect_equal(alloc_sup$cell_area_frac, c(0.75, 0.25, 1))

  dup <- dplyr::mutate(sup_pol, polity_code = "AUS-1901-2025")
  testthat::expect_error(
    whep:::.n_cell_frac(dup, "land_area_ha"),
    class = "whep_crop_allocation_identity"
  )
})

testthat::test_that("spatialize_country_n_to_crops supports polity_code pool_missing (#1833)", {
  totals <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    n_t = 100
  )
  shares <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 2625L,
    area_share = 1
  )
  cells <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 50.25,
    polity_code = "AUS-1901-2025",
    polity_frac = 1,
    cell_area_ha = 1000
  )
  alloc <- list(
    weights = tibble::tibble(
      lon = c(0.25, 0.75),
      lat = 50.25,
      polity_code = "AUS-1901-2025",
      item_prod_code = 536L,
      year = 2010L,
      crop_area_ha = c(75, 25),
      area_weight = c(0.75, 0.25)
    ),
    fallback = tibble::tibble(
      lon = c(0.25, 0.75),
      lat = 50.25,
      polity_code = "AUS-1901-2025",
      year = 2010L,
      cropland_weight = c(0.5, 0.5)
    ),
    share = "polity_frac"
  )
  primary <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value,
    2010L, "AUS-1901-2025", 536L,            2625L,          "ha",  100,
    2010L, "AUS-1901-2025", 550L,            2625L,          "ha",  20
  )
  testthat::expect_warning(
    out <- whep::spatialize_country_n_to_crops(
      totals,
      shares,
      cells,
      resolution = "grid",
      data = list(
        crop_allocation = alloc,
        primary_prod = primary,
        component_policy = "pool_missing"
      )
    ),
    class = "whep_crop_component_coverage"
  )
  testthat::expect_equal(sum(out$n_t), 100)
  testthat::expect_true(all(out$method_crop_components == "pool_missing"))
  testthat::expect_false("area_code" %in% names(out))

  # Structural fault still aborts on pure polity_code path.
  bad_primary <- dplyr::mutate(
    primary,
    value = dplyr::if_else(.data$item_prod_code == 550L, NA_real_, .data$value)
  )
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      totals,
      shares,
      cells,
      resolution = "grid",
      data = list(
        crop_allocation = alloc,
        primary_prod = bad_primary,
        component_policy = "pool_missing"
      )
    ),
    class = "whep_crop_component_coverage"
  )
})

testthat::test_that(".nbsp_allocation_cbs matches .crop_allocation_cbs across edge cases", {
  alloc <- list(
    weights = tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~reporting_polity_code, ~item_prod_code,
      ~year, ~crop_area_ha, ~area_weight,
      0.25, 50.25, "AUS-1901-2025", "AUS-1901-2025",        15L,
      2010L, 60,            0.6,
      0.75, 50.25, "AUS-1901-2025", "AUS-1901-2025",        15L,
      2010L, 40,            0.4,
      0.25, 50.25, "AUS-1901-2025", "AUS-1901-2025",        536L,
      2010L, 30,            0.3,
      0.75, 50.25, "AUS-1901-2025", "AUS-1901-2025",        550L,
      2010L, 70,            0.7,
      0.25, 50.25, "AUS-1901-2025", "AUS-1901-2025",        27L,
      2010L, 0,             0
    )
  )
  # 1-to-1 item_prod_code -> item_cbs_code (with multi-prod CBS pooling: 536+550)
  items_1to1 <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L,             2511L,
    536L,            2625L,
    550L,            2625L,
    27L,             2807L
  )
  ref_1to1 <- whep:::.crop_allocation_cbs(alloc, items_1to1)
  opt_1to1 <- whep:::.nbsp_allocation_cbs(alloc, items_1to1)
  testthat::expect_identical(names(opt_1to1), names(ref_1to1))
  testthat::expect_equal(opt_1to1, ref_1to1, tolerance = 1e-12)

  # Many-to-many fallback when item_prod_codes repeats a prod code
  items_m2m <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L,             2511L,
    15L,             2512L
  )
  ref_m2m <- whep:::.crop_allocation_cbs(alloc, items_m2m)
  opt_m2m <- whep:::.nbsp_allocation_cbs(alloc, items_m2m)
  testthat::expect_equal(opt_m2m, ref_m2m, tolerance = 1e-12)

  # Empty weights / unmatched items return typed zero-row tibble
  empty_opt <- whep:::.nbsp_allocation_cbs(
    alloc,
    tibble::tibble(item_prod_code = 9999L, item_cbs_code = 9999L)
  )
  empty_ref <- whep:::.crop_allocation_cbs(
    alloc,
    tibble::tibble(item_prod_code = 9999L, item_cbs_code = 9999L)
  )
  testthat::expect_identical(empty_opt, empty_ref)
})

testthat::test_that(".nbsp_rate_shares_dt handles zero rows, zero rates, and imputation", {
  empty <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    area_ha = double(),
    kg_n_ha = double()
  )
  out_empty <- whep:::.nbsp_rate_shares_dt(empty)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_identical(
    names(out_empty),
    c("year", "polity_code", "item_cbs_code", "area_share", "method_synthetic")
  )

  joined <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~area_ha, ~kg_n_ha,
    2010L, "AUS-1901-2025", 2511L,          100,      80,
    2010L, "AUS-1901-2025", 2807L,          50,       NA_real_,
    2010L, "ARM-1991-2025", 2511L,          60,       0,
    2010L, "ARM-1991-2025", 2807L,          40,       0,
    2010L, "ALB-1913-2025", 2511L,          30,       NA_real_,
    2010L, "ALB-1913-2025", 2807L,          70,       NA_real_
  )
  out <- whep:::.nbsp_rate_shares_dt(joined)
  sums <- dplyr::summarise(
    out,
    tot = sum(.data$area_share),
    .by = c("year", "polity_code")
  )
  testthat::expect_equal(sums$tot, c(1, 1, 1), tolerance = 1e-12)
  # AUS imputed 80 to 2807 -> weights 8000 and 4000 -> 2/3, 1/3, method coello
  aus <- out[out$polity_code == "AUS-1901-2025", ]
  testthat::expect_equal(aus$area_share, c(2 / 3, 1 / 3), tolerance = 1e-12)
  testthat::expect_true(all(aus$method_synthetic == "coello"))
  # ARM all-zero rates and ALB all-NA rates fall back to area_share
  arm <- out[out$polity_code == "ARM-1991-2025", ]
  testthat::expect_equal(arm$area_share, c(0.6, 0.4), tolerance = 1e-12)
  testthat::expect_true(all(arm$method_synthetic == "area_share"))
  alb <- out[out$polity_code == "ALB-1913-2025", ]
  testthat::expect_equal(alb$area_share, c(0.3, 0.7), tolerance = 1e-12)
  testthat::expect_true(all(alb$method_synthetic == "area_share"))
})

testthat::test_that(".n_gridded_crops_polity and .n_land_share handle empty and edge inputs", {
  gc_in <- tibble::tribble(
    ~lon,  ~lat,   ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha,
    ~irrigated_ha,
    0.251, 50.254, "AUS-1901-2025", 15L,             2010L, 40,          20,
    0.249, 50.246, "AUS-1901-2025", 15L,             2010L, 20,          20,
    0.75,  50.25,  "AUS-1901-2025", 15L,             2010L, 100,         0,
    0.75,  50.25,  "AUS-1901-2025", 27L,             2011L, 50,          0
  )
  alloc <- whep:::.n_gridded_crops_polity(gc_in, 2010L, "land_area_ha")
  testthat::expect_identical(unique(alloc$weights$year), 2010L)
  testthat::expect_equal(sum(alloc$weights$area_weight), 1, tolerance = 1e-12)
  testthat::expect_equal(
    sum(alloc$fallback$cropland_weight),
    1,
    tolerance = 1e-12
  )
  # 2010 row sums: 100 at 0.25 and 100 at 0.75 -> 0.5 each
  testthat::expect_equal(alloc$weights$area_weight, c(0.5, 0.5))

  # Empty matching year returns empty checked allocation
  alloc_empty <- whep:::.n_gridded_crops_polity(gc_in, 1999L, "land_area_ha")
  testthat::expect_identical(nrow(alloc_empty$weights), 0L)
  testthat::expect_identical(nrow(alloc_empty$fallback), 0L)

  # Zero-row support in .n_land_share
  empty_sup <- tibble::tibble(
    lon = double(),
    lat = double(),
    polity_code = character(),
    land_area_ha = double()
  )
  out_sup <- whep:::.n_land_share(empty_sup)
  testthat::expect_identical(nrow(out_sup), 0L)
  testthat::expect_true("cell_frac" %in% names(out_sup))
})

# ---- Hardened offline invariants and edge cases ------------------------------

testthat::test_that("build_cell_polity enforces argument, area, and schema invariants", {
  # 1. Spherical cell_area_ha invariants: positive, symmetric in lat,
  #    strictly decreasing with |lat|, and invariant in lon.
  lat_grid <- tibble::tribble(
    ~lon,   ~lat,  ~area_code, ~polity_frac,
    -120.25,  0.25,       10L,          1.0,
      45.25,  0.25,       10L,          1.0,
       0.25, -0.25,       10L,          1.0,
       0.25, 45.25,       10L,          1.0,
       0.25, -45.25,      10L,          1.0,
       0.25, 89.75,       10L,          1.0
  )
  lat_path <- .nbs_write_grid(lat_grid)
  res_lat <- whep::build_cell_polity(polity_fraction_path = lat_path)
  testthat::expect_true(all(is.finite(res_lat$cell_area_ha)))
  testthat::expect_true(all(res_lat$cell_area_ha > 0))
  # Same latitude, different longitude -> identical cell_area_ha
  testthat::expect_equal(res_lat$cell_area_ha[1L], res_lat$cell_area_ha[2L])
  # North/south hemisphere symmetry
  testthat::expect_equal(res_lat$cell_area_ha[1L], res_lat$cell_area_ha[3L])
  testthat::expect_equal(res_lat$cell_area_ha[4L], res_lat$cell_area_ha[5L])
  # Strictly decreasing from equator to pole
  testthat::expect_gt(res_lat$cell_area_ha[1L], res_lat$cell_area_ha[4L])
  testthat::expect_gt(res_lat$cell_area_ha[4L], res_lat$cell_area_ha[6L])

  # 2. Zero-row parquet returns typed 0-row tibble under both area_key modes
  empty_path <- .nbs_write_grid(tibble::tibble(
    lon = double(),
    lat = double(),
    area_code = integer(),
    polity_frac = double()
  ))
  res_empty_g <- whep::build_cell_polity(
    polity_fraction_path = empty_path,
    area_key = "grid"
  )
  res_empty_p <- whep::build_cell_polity(
    polity_fraction_path = empty_path,
    area_key = "polity_area"
  )
  testthat::expect_identical(nrow(res_empty_g), 0L)
  testthat::expect_named(
    res_empty_g,
    c("lon", "lat", "area_code", "polity_frac", "cell_area_ha")
  )
  testthat::expect_identical(nrow(res_empty_p), 0L)
  testthat::expect_named(
    res_empty_p,
    c(
      "lon",
      "lat",
      "area_code",
      "polity_frac",
      "grid_area_code",
      "cell_area_ha"
    )
  )

  # 3. Argument validation & error contracts
  testthat::expect_error(
    whep::build_cell_polity(
      polity_fraction_path = lat_path,
      containment_overlap = "carve_children"
    ),
    class = "whep_cell_polity_containment_mode"
  )
  testthat::expect_error(
    whep::build_cell_polity(
      polity_fraction_path = lat_path,
      containment_overlap = "invalid"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_cell_polity(
      polity_fraction_path = lat_path,
      year = 2010L,
      reporting_areas = 10L
    ),
    "read_polycell_support"
  )

  # 4. Missing required column in parquet aborts naming cell_polity
  bad_col_path <- .nbs_write_grid(tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L
  ))
  testthat::expect_error(
    whep::build_cell_polity(polity_fraction_path = bad_col_path),
    "cell_polity"
  )

  # 5. Explicit polity_fraction_path wins over WHEP_POLITY_FRACTION_PATH env var
  env_path <- .nbs_write_grid(tibble::tribble(
    ~lon, ~lat,  ~area_code, ~polity_frac,
    0.25, 50.25,       203L,          1.0
  ))
  arg_path <- .nbs_write_grid(tibble::tribble(
    ~lon, ~lat,  ~area_code, ~polity_frac,
    0.25, 50.25,       114L,          1.0
  ))
  withr::local_envvar(WHEP_POLITY_FRACTION_PATH = env_path)
  res_arg <- whep::build_cell_polity(polity_fraction_path = arg_path)
  testthat::expect_identical(res_arg$area_code, 114L)

  # 6. Year-aware delegation forwards all arguments cleanly
  calls <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    .cell_polity_at_year = function(
      year,
      reporting_areas,
      area_key,
      version,
      containment_overlap
    ) {
      calls$args <- list(
        year = year,
        reporting_areas = reporting_areas,
        area_key = area_key,
        version = version,
        containment_overlap = containment_overlap
      )
      tibble::tibble(lon = 0.25, lat = 50.25, polity_code = "AUS-1901-2025")
    },
    .package = "whep"
  )
  yr_out <- whep::build_cell_polity(
    year = 2010L,
    reporting_areas = "AUS-1901-2025",
    area_key = "polity_area",
    version = "20250101T000000Z-abcde",
    containment_overlap = "carve_children"
  )
  testthat::expect_identical(calls$args$year, 2010L)
  testthat::expect_identical(calls$args$reporting_areas, "AUS-1901-2025")
  testthat::expect_identical(calls$args$area_key, "polity_area")
  testthat::expect_identical(calls$args$containment_overlap, "carve_children")
  testthat::expect_identical(yr_out$polity_code, "AUS-1901-2025")
})

testthat::test_that("build_cell_polity collapses folded buckets and propagates restricted access", {
  # Mock a folded crosswalk where 276 and 277 fold onto bucket 206, 68 stays
  # on-bucket, and 10 is absent from the lookup (unmapped stays intact).
  mock_cw <- tibble::tribble(
    ~area_code, ~polity_area_code,
    276L,       206L,
    277L,       206L,
    68L,        68L
  )
  raw_grid <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~polity_frac,
    1.25, 50.25,       277L,          0.3,
    1.25, 50.25,       276L,          0.7,
    2.25, 50.25,        68L,          0.6,
    2.25, 50.25,        10L,          0.4
  )
  grid_path <- .nbs_write_grid(raw_grid)
  testthat::local_mocked_bindings(
    .polity_crosswalk = function() mock_cw,
    .package = "whep"
  )

  # "grid" warns on off-bucket codes (10, 276, 277) and preserves rows
  w_off <- testthat::expect_warning(
    res_grid <- whep::build_cell_polity(
      polity_fraction_path = grid_path,
      area_key = "grid"
    ),
    "cannot join to any polity-keyed national table"
  )
  testthat::expect_match(conditionMessage(w_off), "276")
  testthat::expect_match(conditionMessage(w_off), "277")
  testthat::expect_identical(nrow(res_grid), 4L)

  # "polity_area" sums folded border shares to 1 and records sorted "+" codes
  res_bkt <- whep::build_cell_polity(
    polity_fraction_path = grid_path,
    area_key = "polity_area"
  )
  folded <- dplyr::filter(res_bkt, .data$lon == 1.25)
  testthat::expect_identical(nrow(folded), 1L)
  testthat::expect_identical(folded$area_code, 206L)
  testthat::expect_equal(folded$polity_frac, 1.0)
  testthat::expect_identical(folded$grid_area_code, "276+277")
  # Unmapped code 10 stays visible instead of being dropped
  unmapped <- dplyr::filter(res_bkt, .data$lon == 2.25)
  testthat::expect_setequal(unmapped$area_code, c(10L, 68L))
  testthat::expect_equal(sum(unmapped$polity_frac), 1.0)

  # Restricted provenance from pinned payload survives both area_key modes
  withr::local_envvar(WHEP_POLITY_FRACTION_PATH = "")
  restricted_pin <- whep::whep_carry_access(
    tibble::tribble(
      ~lon, ~lat,  ~area_code, ~polity_frac,
      0.25, 50.25,        68L,          1.0
    ),
    tibble::tibble(data_access = "restricted")
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(...) restricted_pin,
    .package = "whep"
  )
  r_grid <- whep::build_cell_polity(area_key = "grid")
  r_bkt <- whep::build_cell_polity(area_key = "polity_area")
  testthat::expect_identical(whep::whep_data_access(r_grid), "restricted")
  testthat::expect_identical(whep::whep_data_access(r_bkt), "restricted")
})

testthat::test_that("spatialize_country_n_to_crops conserves N, scales linearly, and is permutation-invariant", {
  totals <- tibble::tribble(
    ~year, ~polity_code,    ~n_t,
    2010L, "AAA-1900-2025",  120,
    2010L, "BBB-1900-2025",   80,
    2011L, "AAA-1900-2025",  200,
    2011L, "CCC-1900-2025",   50
  )
  shares <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~area_share,
    2010L, "AAA-1900-2025",          2511L,        0.55,
    2010L, "AAA-1900-2025",          2513L,        0.45,
    2010L, "BBB-1900-2025",          2511L,        1.00,
    2011L, "AAA-1900-2025",          2511L,        0.70,
    2011L, "AAA-1900-2025",          2807L,        0.30,
    2011L, "CCC-1900-2025",          2513L,        1.00
  )
  cells <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~cell_area_ha, ~land_area_ha,
    0.25, 50.25, "AAA-1900-2025",          3000,          1200,
    0.25, 50.25, "BBB-1900-2025",          3000,          1800,
    0.75, 50.25, "AAA-1900-2025",          3000,          2500,
    1.25, 50.25, "CCC-1900-2025",          3000,          2000
  )
  alloc <- list(
    weights = tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha, ~area_weight,
      0.25, 50.25, "AAA-1900-2025",             15L, 2010L,           300,          0.3,
      0.75, 50.25, "AAA-1900-2025",             15L, 2010L,           700,          0.7,
      0.25, 50.25, "BBB-1900-2025",             15L, 2010L,           400,          1.0,
      0.25, 50.25, "AAA-1900-2025",             15L, 2011L,           600,          0.6,
      0.75, 50.25, "AAA-1900-2025",             15L, 2011L,           400,          0.4,
      0.25, 50.25, "AAA-1900-2025",             27L, 2011L,           100,          0.2,
      0.75, 50.25, "AAA-1900-2025",             27L, 2011L,           400,          0.8
    ),
    fallback = tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~year, ~cropland_weight,
      0.25, 50.25, "AAA-1900-2025", 2010L,             0.25,
      0.75, 50.25, "AAA-1900-2025", 2010L,             0.75,
      0.25, 50.25, "BBB-1900-2025", 2010L,             1.00,
      0.25, 50.25, "AAA-1900-2025", 2011L,             0.50,
      0.75, 50.25, "AAA-1900-2025", 2011L,             0.50,
      1.25, 50.25, "CCC-1900-2025", 2011L,             1.00
    ),
    share = "land_area_ha"
  )

  # Run baseline (barley 2513 falls back to cropland in 2010 & 2011)
  out <- suppressWarnings(whep::spatialize_country_n_to_crops(
    totals,
    shares,
    cells,
    resolution = "grid",
    data = list(crop_allocation = alloc)
  ))

  # 1. Strict non-negativity and finiteness
  testthat::expect_true(all(is.finite(out$n_t)))
  testthat::expect_true(all(out$n_t >= 0))

  # 2. Exact conservation per (year, polity_code) and per crop
  by_pol <- out |>
    dplyr::summarise(n_t = sum(.data$n_t), .by = c("year", "polity_code")) |>
    dplyr::arrange(.data$year, .data$polity_code)
  exp_pol <- dplyr::arrange(totals, .data$year, .data$polity_code)
  testthat::expect_equal(by_pol$n_t, exp_pol$n_t, tolerance = 1e-12)
  testthat::expect_equal(sum(out$n_t), sum(totals$n_t), tolerance = 1e-12)

  pc_ref <- whep::spatialize_country_n_to_crops(
    totals,
    shares,
    NULL,
    resolution = "polity_crop"
  ) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$item_cbs_code)
  by_crop <- out |>
    dplyr::summarise(
      n_t = sum(.data$n_t),
      .by = c("year", "polity_code", "item_cbs_code")
    ) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$item_cbs_code)
  testthat::expect_equal(by_crop$n_t, pc_ref$n_t, tolerance = 1e-12)

  # 3. Linear scaling invariance (homogeneity of degree 1)
  scale_k <- 3.5
  out_scaled <- suppressWarnings(whep::spatialize_country_n_to_crops(
    dplyr::mutate(totals, n_t = .data$n_t * scale_k),
    shares,
    cells,
    resolution = "grid",
    data = list(crop_allocation = alloc)
  ))
  ord_cols <- c("year", "polity_code", "item_cbs_code", "lon", "lat")
  o1 <- dplyr::arrange(out, dplyr::across(dplyr::all_of(ord_cols)))
  o2 <- dplyr::arrange(out_scaled, dplyr::across(dplyr::all_of(ord_cols)))
  testthat::expect_equal(o2$n_t, o1$n_t * scale_k, tolerance = 1e-12)

  # 4. Row-permutation invariance
  alloc_rev <- list(
    weights = alloc$weights[rev(seq_len(nrow(alloc$weights))), ],
    fallback = alloc$fallback[rev(seq_len(nrow(alloc$fallback))), ],
    share = alloc$share
  )
  out_perm <- suppressWarnings(whep::spatialize_country_n_to_crops(
    totals[rev(seq_len(nrow(totals))), ],
    shares[rev(seq_len(nrow(shares))), ],
    cells[rev(seq_len(nrow(cells))), ],
    resolution = "grid",
    data = list(crop_allocation = alloc_rev)
  ))
  o3 <- dplyr::arrange(out_perm, dplyr::across(dplyr::all_of(ord_cols)))
  testthat::expect_equal(o3$n_t, o1$n_t, tolerance = 1e-12)
})

testthat::test_that("spatialize_country_n_to_crops handles 0-row, all-zero, single-row, and split stamps", {
  # 1. Zero-row inputs at polity_crop (native and legacy)
  t0_pol <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    n_t = double()
  )
  s0_pol <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    area_share = double()
  )
  pc0_pol <- whep::spatialize_country_n_to_crops(
    t0_pol,
    s0_pol,
    NULL,
    resolution = "polity_crop"
  )
  testthat::expect_identical(nrow(pc0_pol), 0L)
  testthat::expect_named(
    pc0_pol,
    c("year", "polity_code", "item_cbs_code", "n_t")
  )

  t0_leg <- tibble::tibble(
    year = integer(),
    area_code = integer(),
    n_t = double()
  )
  s0_leg <- tibble::tibble(
    year = integer(),
    area_code = integer(),
    item_cbs_code = integer(),
    area_share = double()
  )
  pc0_leg <- whep::spatialize_country_n_to_crops(
    t0_leg,
    s0_leg,
    NULL,
    resolution = "polity_crop"
  )
  testthat::expect_identical(nrow(pc0_leg), 0L)
  testthat::expect_named(
    pc0_leg,
    c("year", "area_code", "item_cbs_code", "n_t")
  )

  # 2. All-zero and NA n_t totals need no crop shares and return 0 rows cleanly
  tz <- tibble::tribble(
    ~year, ~polity_code,    ~n_t,
    2010L, "AUS-1901-2025",    0,
    2010L, "BWA-1966-2025", NA_real_
  )
  cells1 <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~cell_area_ha, ~land_area_ha,
    0.25, 50.25, "AUS-1901-2025",          3000,          2000
  )
  alloc1 <- list(
    weights = tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha, ~area_weight,
      0.25, 50.25, "AUS-1901-2025",             15L, 2010L,           500,          1.0
    ),
    fallback = tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~year, ~cropland_weight,
      0.25, 50.25, "AUS-1901-2025", 2010L,              1.0
    ),
    share = NULL
  )
  testthat::expect_identical(
    nrow(whep::spatialize_country_n_to_crops(
      tz,
      s0_pol,
      NULL,
      resolution = "polity_crop"
    )),
    0L
  )
  g0 <- whep::spatialize_country_n_to_crops(
    tz,
    s0_pol,
    cells1,
    resolution = "grid",
    data = list(crop_allocation = alloc1)
  )
  testthat::expect_identical(nrow(g0), 0L)

  # 3. Single-row / single-year / single-cell + allocation stamp contracts
  t1 <- tibble::tibble(year = 2010L, polity_code = "AUS-1901-2025", n_t = 42.5)
  s1 <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 2511L,
    area_share = 1.0
  )
  g_null_share <- whep::spatialize_country_n_to_crops(
    t1,
    s1,
    cells1,
    resolution = "grid",
    data = list(crop_allocation = alloc1)
  )
  testthat::expect_identical(nrow(g_null_share), 1L)
  testthat::expect_equal(g_null_share$n_t, 42.5)
  testthat::expect_identical(
    g_null_share$method_polity_split,
    "supplied_allocation"
  )

  # Supplied allocation share defers under split = "auto", aborts on mismatch
  alloc_pf <- alloc1
  alloc_pf$share <- "polity_frac"
  g_auto <- whep::spatialize_country_n_to_crops(
    t1,
    s1,
    cells1,
    resolution = "grid",
    split = "auto",
    data = list(crop_allocation = alloc_pf)
  )
  testthat::expect_identical(g_auto$method_polity_split, "polity_frac")
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      t1,
      s1,
      cells1,
      resolution = "grid",
      split = "land_area_ha",
      data = list(crop_allocation = alloc_pf)
    ),
    class = "whep_crop_allocation_split"
  )
})

testthat::test_that("spatialize_country_n_to_crops rejects invalid keys, duplicates, and static patterns", {
  t_ok <- tibble::tibble(year = 2010L, polity_code = "AUS-1901-2025", n_t = 100)
  s_ok <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 2511L,
    area_share = 1.0
  )
  c_ok <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AUS-1901-2025",
    land_area_ha = 1000,
    cell_area_ha = 3000
  )

  # Invalid enum arguments
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(t_ok, s_ok, NULL, resolution = "cell"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(t_ok, s_ok, NULL, split = "area"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      t_ok,
      s_ok,
      NULL,
      polity_validity = "ignore"
    ),
    class = "rlang_error"
  )

  # Static crop_patterns layer is refused at grid resolution
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      t_ok,
      s_ok,
      c_ok,
      resolution = "grid",
      data = list(crop_patterns = .nbs_crop_patterns())
    ),
    class = "whep_crop_allocation_static_layer"
  )

  # Duplicate positive (year, polity_code) in country_totals aborts (many-to-one)
  t_dup <- dplyr::bind_rows(t_ok, t_ok)
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      t_dup,
      s_ok,
      NULL,
      resolution = "polity_crop"
    )
  )

  # Invalid annual keys (character, fractional, NA) abort
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      dplyr::mutate(t_ok, year = "2010"),
      s_ok,
      NULL,
      resolution = "polity_crop"
    )
  )
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      dplyr::mutate(t_ok, year = 2010.5),
      s_ok,
      NULL,
      resolution = "polity_crop"
    )
  )
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      t_ok,
      dplyr::mutate(s_ok, year = NA_integer_),
      NULL,
      resolution = "polity_crop"
    )
  )

  # Invalid polity_code values (blank, NA, numeric) abort with identity class
  for (bad_code in list("   ", NA_character_, 10L)) {
    testthat::expect_error(
      whep::spatialize_country_n_to_crops(
        dplyr::mutate(t_ok, polity_code = bad_code),
        s_ok,
        NULL,
        resolution = "polity_crop"
      ),
      class = "whep_crop_allocation_identity"
    )
  }

  # Mixed identity modes at grid resolution abort
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      .nbs_country_totals(),
      .nbs_crop_shares(),
      c_ok,
      resolution = "grid"
    ),
    class = "whep_crop_allocation_identity"
  )
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      t_ok,
      s_ok,
      .nbs_cell_polity(),
      resolution = "grid"
    ),
    class = "whep_crop_allocation_identity"
  )

  # Non-finite / non-numeric land_area_ha aborts; all-landless warns & drops all
  for (bad_val in list(Inf, -Inf, NaN, "1000")) {
    bad_sup <- dplyr::mutate(c_ok, land_area_ha = bad_val)
    testthat::expect_error(
      whep:::.n_cell_frac(bad_sup, "land_area_ha"),
      "finite and non-negative"
    )
  }
  all_dry <- dplyr::mutate(c_ok, land_area_ha = 0)
  testthat::expect_warning(
    dry_out <- whep:::.n_cell_frac(all_dry, "land_area_ha"),
    "land_area_ha"
  )
  testthat::expect_identical(nrow(dry_out), 0L)
})

testthat::test_that("polity_crop preserves restricted shares and DT inputs stay immutable", {
  # Restricted crop_shares propagates through polity_crop in native & legacy modes
  t_pol <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    n_t = 100
  )
  s_pol_r <- whep::whep_carry_access(
    tibble::tibble(
      year = 2010L,
      polity_code = "AUS-1901-2025",
      item_cbs_code = c(2511L, 2807L),
      area_share = c(0.6, 0.4)
    ),
    tibble::tibble(data_access = "restricted")
  )
  pc_pol_r <- whep::spatialize_country_n_to_crops(
    t_pol,
    s_pol_r,
    NULL,
    resolution = "polity_crop"
  )
  testthat::expect_identical(whep::whep_data_access(pc_pol_r), "restricted")
  testthat::expect_equal(sum(pc_pol_r$n_t), 100)

  s_leg_r <- whep::whep_carry_access(
    .nbs_crop_shares(),
    tibble::tibble(data_access = "restricted")
  )
  pc_leg_r <- whep::spatialize_country_n_to_crops(
    .nbs_country_totals(),
    s_leg_r,
    NULL,
    resolution = "polity_crop"
  )
  testthat::expect_identical(whep::whep_data_access(pc_leg_r), "restricted")
  testthat::expect_identical(
    anyDuplicated(names(attributes(pc_leg_r))),
    0L
  )

  # data.table inputs match tibble output identically and are not mutated
  t_dt <- data.table::as.data.table(t_pol)
  s_dt <- data.table::data.table(
    year = c(2010L, 2010L),
    polity_code = c("AUS-1901-2025", "AUS-1901-2025"),
    item_cbs_code = c(2511L, 2807L),
    area_share = c(0.6, 0.4)
  )
  t_snap <- serialize(t_dt, NULL)
  s_snap <- serialize(s_dt, NULL)
  pc_dt <- whep::spatialize_country_n_to_crops(
    t_dt,
    s_dt,
    NULL,
    resolution = "polity_crop"
  )
  pc_tbl <- whep::spatialize_country_n_to_crops(
    t_pol,
    tibble::as_tibble(s_dt),
    NULL,
    resolution = "polity_crop"
  )
  testthat::expect_identical(serialize(t_dt, NULL), t_snap)
  testthat::expect_identical(serialize(s_dt, NULL), s_snap)
  testthat::expect_identical(tibble::as_tibble(pc_dt), pc_tbl)
})

testthat::test_that("crop-area, rate-share, and cropland-weight helpers satisfy edge invariants", {
  # 1. .n_crop_area_ha & .n_crop_area_shares: grassland exclusion, unit filter,
  #    duplicate summing, non-positive drop, and DT immutability
  prod_dt <- data.table::data.table(
    year = c(2010L, 2010L, 2010L, 2010L, 2010L, 2010L, 2010L, 2010L, 2010L),
    polity_code = rep("AUS-1901-2025", 9L),
    item_cbs_code = c(
      2511L,
      2511L,
      2807L,
      3000L,
      3002L,
      3003L,
      2513L,
      2514L,
      NA_integer_
    ),
    unit = c("ha", "ha", "ha", "ha", "ha", "ha", "tonnes", "ha", "ha"),
    value = c(30, 50, 20, 500, 400, 300, 999, -10, 100)
  )
  prod_snap <- serialize(prod_dt, NULL)
  ha_out <- whep:::.n_crop_area_ha(prod_dt)
  sh_out <- whep:::.n_crop_area_shares(prod_dt)
  testthat::expect_identical(serialize(prod_dt, NULL), prod_snap)
  testthat::expect_s3_class(ha_out, "tbl_df")
  testthat::expect_null(attr(ha_out, ".internal.selfref", exact = TRUE))
  testthat::expect_setequal(ha_out$item_cbs_code, c(2511L, 2807L))
  testthat::expect_equal(
    ha_out$area_ha[ha_out$item_cbs_code == 2511L],
    80
  )
  testthat::expect_equal(sum(sh_out$area_share), 1.0, tolerance = 1e-12)
  testthat::expect_equal(
    sh_out$area_share[sh_out$item_cbs_code == 2511L],
    0.8
  )

  # All rows filtered out -> typed 0-row tibbles (native and legacy)
  none_pol <- dplyr::filter(tibble::as_tibble(prod_dt), .data$unit == "tonnes")
  testthat::expect_identical(nrow(whep:::.n_crop_area_shares(none_pol)), 0L)
  none_leg <- tibble::tibble(
    year = 2010L,
    area_code = 10L,
    item_cbs_code = 3000L,
    unit = "ha",
    value = 100
  )
  sh0_leg <- whep:::.n_crop_area_shares(none_leg)
  testthat::expect_identical(nrow(sh0_leg), 0L)
  testthat::expect_named(
    sh0_leg,
    c("year", "area_code", "item_cbs_code", "area_share")
  )

  # 2. .nbsp_rate_shares_dt: negative/Inf rates treated as missing and imputed,
  #    and uniform positive scaling of rates leaves shares invariant
  joined <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~area_ha, ~kg_n_ha,
    2010L, "AUS-1901-2025",          2511L,      100,      120,
    2010L, "AUS-1901-2025",          2513L,      100,        0,
    2010L, "AUS-1901-2025",          2514L,      100,      -15,
    2010L, "AUS-1901-2025",          2807L,      100,      Inf
  )
  r1 <- whep:::.nbsp_rate_shares_dt(joined)
  # Observed non-negative finite rates are 120 and 0 -> mean = 60.
  # Weights: 120, 0, 60, 60 (sum = 240) -> shares 0.5, 0, 0.25, 0.25.
  testthat::expect_equal(
    r1$area_share,
    c(0.5, 0, 0.25, 0.25),
    tolerance = 1e-12
  )
  testthat::expect_equal(sum(r1$area_share), 1.0, tolerance = 1e-12)
  testthat::expect_true(all(r1$method_synthetic == "coello"))
  r2 <- whep:::.nbsp_rate_shares_dt(
    dplyr::mutate(joined, kg_n_ha = .data$kg_n_ha * 2.5)
  )
  testthat::expect_equal(r2$area_share, r1$area_share, tolerance = 1e-12)

  # 3. .n_cropland_cell_weights: disjoint coordinates & all-zero type_ha -> 0 rows
  ch_disjoint <- tibble::tibble(
    lon = 9.25,
    lat = 9.25,
    year = 2010L,
    type_ha = 500
  )
  cp_pol <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AUS-1901-2025",
    cell_frac = 1
  )
  cp_leg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    cell_frac = 1
  )
  cw0_pol <- whep:::.n_cropland_cell_weights(ch_disjoint, cp_pol)
  cw0_leg <- whep:::.n_cropland_cell_weights(ch_disjoint, cp_leg)
  testthat::expect_identical(nrow(cw0_pol), 0L)
  testthat::expect_named(
    cw0_pol,
    c("lon", "lat", "polity_code", "year", "cropland_share")
  )
  testthat::expect_identical(nrow(cw0_leg), 0L)
  testthat::expect_named(
    cw0_leg,
    c("lon", "lat", "area_code", "year", "cropland_share")
  )
  ch_zero <- tibble::tibble(lon = 0.25, lat = 50.25, year = 2010L, type_ha = 0)
  testthat::expect_identical(
    nrow(whep:::.n_cropland_cell_weights(ch_zero, cp_pol)),
    0L
  )
})

testthat::test_that("grid surface, vocabulary, item-map, and polity-year uncelled helpers work offline", {
  # 1. .n_cropland_ha & .n_read_type_cropland: year filter, NA sum, missing col
  tc_dt <- data.table::data.table(
    lon = c(0.25, 0.25, 0.25),
    lat = c(50.25, 50.25, 50.25),
    year = c(2010L, 2010L, 2011L),
    luh2_type = c("c3ann", "c4ann", "c3ann"),
    type_ha = c(300, NA_real_, 500)
  )
  tc_snap <- serialize(tc_dt, NULL)
  ch <- whep:::.n_cropland_ha(list(type_cropland = tc_dt), 2010L)
  testthat::expect_identical(serialize(tc_dt, NULL), tc_snap)
  testthat::expect_identical(nrow(ch), 1L)
  testthat::expect_equal(ch$type_ha, 300)
  testthat::expect_error(
    whep:::.n_read_type_cropland(dplyr::select(tc_dt, -"type_ha"), 2010L),
    "type_cropland"
  )

  # 2. .n_read_parquet_env aborts when unset, reads tibble when set
  withr::local_envvar(WHEP_TEST_PQ_ENV = "")
  testthat::expect_error(
    whep:::.n_read_parquet_env("WHEP_TEST_PQ_ENV"),
    "WHEP_TEST_PQ_ENV"
  )
  pq_path <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(tibble::tibble(x = 1:3), pq_path)
  withr::local_envvar(WHEP_TEST_PQ_ENV = pq_path)
  pq_out <- whep:::.n_read_parquet_env("WHEP_TEST_PQ_ENV")
  testthat::expect_s3_class(pq_out, "tbl_df")
  testthat::expect_equal(pq_out$x, 1:3)

  # 3. .n_sort_vocab, .n_surface_source_label, .n_check_override_vocab branches
  testthat::expect_identical(
    whep:::.n_sort_vocab(c("10", "2", NA, "2", "100")),
    c("2", "10", "100")
  )
  testthat::expect_identical(
    whep:::.n_sort_vocab(c("b", "a", NA)),
    c("a", "b")
  )
  testthat::expect_identical(whep:::.n_sort_vocab(c(NA, NA)), character())
  testthat::expect_identical(
    whep:::.n_surface_source_label("custom", "x"),
    "custom"
  )
  testthat::expect_null(whep:::.n_check_override_vocab(
    tibble::tibble(a = 1),
    NULL,
    "a",
    "E",
    "p",
    "al"
  ))
  testthat::expect_null(whep:::.n_check_override_vocab(
    tibble::tibble(a = 1),
    c(NA, NA),
    "a",
    "E",
    "p",
    "al"
  ))
  # Missing vocab_col in override flags every reference item as missing
  w_miss <- testthat::expect_warning(
    whep:::.n_check_override_vocab(
      tibble::tibble(other = 1L),
      c("c3ann", "c4ann"),
      "luh2_type",
      "WHEP_TYPE_CROPLAND_PATH",
      "/tmp/x.parquet",
      "spatialize-type-cropland"
    ),
    class = "whep_override_vocab_drift"
  )
  testthat::expect_setequal(w_miss$missing, c("c3ann", "c4ann"))
  testthat::expect_length(w_miss$extra, 0L)
  # Extra-only drift warns without missing bullet
  w_extra <- testthat::expect_warning(
    whep:::.n_check_override_vocab(
      tibble::tibble(luh2_type = c("c3ann", "extra_type")),
      "c3ann",
      "luh2_type",
      "WHEP_TYPE_CROPLAND_PATH",
      "/tmp/x.parquet",
      "spatialize-type-cropland"
    ),
    class = "whep_override_vocab_drift"
  )
  testthat::expect_length(w_extra$missing, 0L)
  testthat::expect_identical(w_extra$extra, "extra_type")

  # 4. .n_item_prod_codes unknown code returns typed 0-row tibble
  ip0 <- whep:::.n_item_prod_codes(999999L)
  testthat::expect_identical(nrow(ip0), 0L)
  testthat::expect_named(ip0, c("item_prod_code", "item_cbs_code"))

  # 5. .n_gridded_crops_polity: all-zero area, reporting_polity_code, missing col
  gc_zero <- tibble::tribble(
    ~lon, ~lat,  ~reporting_polity_code, ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    0.25, 50.25, "AUS-1901-2025",                    15L, 2010L,           0,             0
  )
  alloc_z <- whep:::.n_gridded_crops_polity(gc_zero, 2010L, "land_area_ha")
  testthat::expect_identical(nrow(alloc_z$weights), 0L)
  testthat::expect_identical(nrow(alloc_z$fallback), 0L)
  testthat::expect_error(
    whep:::.n_gridded_crops_polity(
      dplyr::select(gc_zero, -"irrigated_ha"),
      2010L,
      "land_area_ha"
    ),
    "gridded_crops"
  )

  # 6. .n_grid_matched & .n_grid_unmatched empty pattern_weights routes to fallback
  pc_one <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 2513L,
    n_t = 25
  )
  pw_empty <- tibble::tibble(
    lon = double(),
    lat = double(),
    polity_code = character(),
    year = integer(),
    item_cbs_code = integer(),
    cell_share = double()
  )
  cw_one <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(50.25, 50.25),
    polity_code = c("AUS-1901-2025", "AUS-1901-2025"),
    year = c(2010L, 2010L),
    cropland_share = c(0.2, 0.8)
  )
  testthat::expect_identical(
    nrow(whep:::.n_grid_matched(pc_one, pw_empty, "land_area_ha")),
    0L
  )
  testthat::expect_warning(
    fb_out <- whep:::.n_grid_unmatched(
      pc_one,
      pw_empty,
      cw_one,
      "land_area_ha"
    ),
    "2513"
  )
  testthat::expect_equal(fb_out$n_t, c(5, 20))
  testthat::expect_equal(sum(fb_out$n_t), 25)

  # 7. Polity-native .n_drop_uncelled_fertilizer drops only the uncelled year
  #    and conserves mass when a polity is supported in one year but not another
  fert_multi <- tibble::tribble(
    ~Element,           ~Item,                         ~Year, ~polity_code,    ~Value,
    "Agricultural Use", "Nutrient nitrogen N (total)", 1990L, "AUS-1901-2025",    200,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, "AUS-1901-2025",    500,
    "Agricultural Use", "Nutrient nitrogen N (total)", 1990L, "BWA-1966-2025",    100,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, "BWA-1966-2025",    100
  )
  sup_multi <- tibble::tribble(
    ~year, ~polity_code,
    1990L, "BWA-1966-2025",
    2015L, "AUS-1901-2025",
    2015L, "BWA-1966-2025"
  )
  dropped <- whep:::.n_drop_uncelled_fertilizer(fert_multi, sup_multi)
  testthat::expect_identical(dropped$removed$year, 1990L)
  testthat::expect_identical(dropped$removed$polity_code, "AUS-1901-2025")
  testthat::expect_equal(dropped$removed$synthetic_n_t, 200)
  kept_sum <- sum(whep:::.synthetic_n_polity(dropped$fertilizer)$synthetic_n_t)
  testthat::expect_equal(kept_sum + sum(dropped$removed$synthetic_n_t), 900)
})

# ---- Bugfix regression tests (whep#2168 bugs 1-8) ----------------------------

testthat::test_that(".n_drop_uncelled_fertilizer conserves mass on multi-year raw FAOSTAT rows", {
  fert <- tibble::tribble(
    ~Element,           ~Item,                             ~Year, ~`Area Code`, ~Value,
    "Agricultural Use", "Nutrient nitrogen N (total)",     1990L,          10L,    200,
    "Agricultural Use", "Nutrient phosphate P2O5 (total)", 1990L,          10L,     25,
    "Agricultural Use", "Nutrient nitrogen N (total)",     2015L,          10L,    500,
    "Agricultural Use", "Nutrient nitrogen N (total)",     1990L,          20L,    100,
    "Agricultural Use", "Nutrient nitrogen N (total)",     2015L,          20L,    100
  )
  sup_leg <- tibble::tribble(
    ~year, ~area_code,
    1990L,        20L,
    2015L,        10L,
    2015L,        20L
  )
  out_leg <- whep:::.n_drop_uncelled_fertilizer(fert, sup_leg, action = "drop")
  kept_leg <- whep:::.synthetic_n_country(out_leg$fertilizer)
  testthat::expect_equal(
    sum(kept_leg$synthetic_n_t) + sum(out_leg$removed$synthetic_n_t),
    900
  )
  testthat::expect_identical(out_leg$removed$year, 1990L)
  testthat::expect_identical(out_leg$removed$area_code, 10L)
  testthat::expect_true(any(
    out_leg$fertilizer$Year == 2015L & out_leg$fertilizer[["Area Code"]] == 10L
  ))
  testthat::expect_false(any(
    out_leg$fertilizer$Year == 1990L & out_leg$fertilizer[["Area Code"]] == 10L
  ))

  sup_pol <- tibble::tribble(
    ~year, ~polity_code,
    1990L, "BWA-1966-2025",
    2015L, "AUS-1901-2025",
    2015L, "BWA-1966-2025"
  )
  out_pol <- whep:::.n_drop_uncelled_fertilizer(fert, sup_pol, action = "drop")
  kept_pol <- whep:::.synthetic_n_polity(out_pol$fertilizer)
  testthat::expect_equal(
    sum(kept_pol$synthetic_n_t) + sum(out_pol$removed$synthetic_n_t),
    900
  )
  testthat::expect_identical(out_pol$removed$year, 1990L)
  testthat::expect_identical(out_pol$removed$polity_code, "AUS-1901-2025")
  testthat::expect_true(any(
    out_pol$fertilizer$Year == 2015L & out_pol$fertilizer[["Area Code"]] == 10L
  ))
})

testthat::test_that(".n_land_share normalises cell_frac per (lon, lat, year) on multi-year support", {
  sup <- tibble::tribble(
    ~lon, ~lat,  ~year, ~polity_code,    ~land_area_ha, ~cell_area_ha,
    0.25, 50.25, 2010L, "AUS-1901-2025",          1000,          3000,
    0.25, 50.25, 2011L, "AUS-1901-2025",          1000,          3000,
    0.75, 50.25, 2010L, "AUS-1901-2025",           600,          3000,
    0.75, 50.25, 2010L, "ESP-1978-2025",           400,          3000,
    0.75, 50.25, 2011L, "AUS-1901-2025",           200,          3000,
    0.75, 50.25, 2011L, "ESP-1978-2025",           800,          3000
  )
  out <- whep:::.n_cell_frac(sup, "land_area_ha")
  testthat::expect_equal(out$cell_frac, c(1, 1, 0.6, 0.4, 0.2, 0.8))
  sums <- dplyr::summarise(
    out,
    s = sum(.data$cell_frac),
    .by = c("lon", "lat", "year")
  )
  testthat::expect_equal(sums$s, rep(1, nrow(sums)))
})

testthat::test_that(".n_check_polity_key and .n_cell_frac accept data.table cell_polity cleanly", {
  sup_dt <- data.table::data.table(
    lon = c(0.25, 0.75),
    lat = c(50.25, 50.25),
    polity_code = c("AUS-1901-2025", "AUS-1901-2025"),
    land_area_ha = c(1000, 2000),
    cell_area_ha = c(3000, 3000)
  )
  snap <- serialize(sup_dt, NULL)
  out <- whep:::.n_cell_frac(sup_dt, "land_area_ha")
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_false(data.table::is.data.table(out))
  testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(out$cell_frac, c(1, 1))
  testthat::expect_identical(serialize(sup_dt, NULL), snap)

  dup_dt <- data.table::data.table(
    lon = c(0.25, 0.25),
    lat = c(50.25, 50.25),
    polity_code = c("AUS-1901-2025", "AUS-1901-2025"),
    land_area_ha = c(1000, 1000),
    cell_area_ha = c(3000, 3000)
  )
  testthat::expect_error(
    whep:::.n_cell_frac(dup_dt, "land_area_ha"),
    class = "whep_crop_allocation_identity"
  )
})

testthat::test_that("spatialize_country_n_to_crops and helpers carry restricted provenance", {
  mk_res <- function(tbl) {
    whep::whep_carry_access(
      tbl,
      tibble::tibble(data_access = "restricted")
    )
  }
  tot_pub <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    n_t = 100
  )
  sh_pub <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 2511L,
    area_share = 1
  )
  cp_pub <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AUS-1901-2025",
    land_area_ha = 2000,
    cell_area_ha = 3000
  )
  alloc_pub <- list(
    weights = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      polity_code = "AUS-1901-2025",
      item_prod_code = 15L,
      year = 2010L,
      crop_area_ha = 500,
      area_weight = 1
    ),
    fallback = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      polity_code = "AUS-1901-2025",
      year = 2010L,
      cropland_weight = 1
    ),
    share = "land_area_ha"
  )

  # polity_crop with restricted country_totals or crop_shares
  pc_t <- whep::spatialize_country_n_to_crops(
    mk_res(tot_pub),
    sh_pub,
    NULL,
    resolution = "polity_crop"
  )
  pc_s <- whep::spatialize_country_n_to_crops(
    tot_pub,
    mk_res(sh_pub),
    NULL,
    resolution = "polity_crop"
  )
  testthat::expect_identical(whep::whep_data_access(pc_t), "restricted")
  testthat::expect_identical(whep::whep_data_access(pc_s), "restricted")

  # grid with restricted totals, cell_polity, or crop_allocation
  g_t <- whep::spatialize_country_n_to_crops(
    mk_res(tot_pub),
    sh_pub,
    cp_pub,
    resolution = "grid",
    data = list(crop_allocation = alloc_pub)
  )
  g_cp <- whep::spatialize_country_n_to_crops(
    tot_pub,
    sh_pub,
    mk_res(cp_pub),
    resolution = "grid",
    data = list(crop_allocation = alloc_pub)
  )
  alloc_res <- list(
    weights = mk_res(alloc_pub$weights),
    fallback = alloc_pub$fallback,
    share = "land_area_ha"
  )
  g_al <- whep::spatialize_country_n_to_crops(
    tot_pub,
    sh_pub,
    cp_pub,
    resolution = "grid",
    data = list(crop_allocation = alloc_res)
  )
  testthat::expect_identical(whep::whep_data_access(g_t), "restricted")
  testthat::expect_identical(whep::whep_data_access(g_cp), "restricted")
  testthat::expect_identical(whep::whep_data_access(g_al), "restricted")

  # Helpers: .nbsp_allocation_cbs, .n_crop_area_shares, .n_cropland_cell_weights
  map1 <- tibble::tibble(item_prod_code = 15L, item_cbs_code = 2511L)
  cbs_w <- whep:::.nbsp_allocation_cbs(alloc_res, map1)
  testthat::expect_identical(whep::whep_data_access(cbs_w), "restricted")

  prod_res <- mk_res(tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 2511L,
    unit = "ha",
    value = 500
  ))
  testthat::expect_identical(
    whep::whep_data_access(whep:::.n_crop_area_ha(prod_res)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.n_crop_area_shares(prod_res)),
    "restricted"
  )
  crop_ha <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 2010L,
    type_ha = 500
  )
  cw <- whep:::.n_cropland_cell_weights(
    mk_res(crop_ha),
    whep:::.n_cell_frac(cp_pub, "land_area_ha")
  )
  testthat::expect_identical(whep::whep_data_access(cw), "restricted")
})

testthat::test_that("spatialize_country_n_to_crops handles 0-row and all-zero totals with engine_inputs", {
  tz <- tibble::tibble(year = 2010L, area_code = 10L, n_t = 0)
  t0 <- tibble::tibble(year = integer(), area_code = integer(), n_t = double())
  sz <- tibble::tibble(
    year = 2010L,
    area_code = 10L,
    item_cbs_code = 2511L,
    area_share = 1
  )
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    polity_frac = 1,
    cell_area_ha = 3000
  )
  d <- list(
    engine_inputs = list(
      country_areas = tibble::tibble(
        year = 2010L,
        area_code = 10L,
        item_prod_code = 15L,
        harvested_area_ha = 100
      ),
      crop_patterns = tibble::tibble(
        lon = 0.25,
        lat = 50.25,
        item_prod_code = 15L,
        harvest_fraction = 0.5
      ),
      gridded_cropland = tibble::tibble(
        lon = 0.25,
        lat = 50.25,
        year = 2010L,
        cropland_ha = 500
      )
    ),
    fodder_patterns = tibble::tibble(
      lon = double(),
      lat = double(),
      item_prod_code = integer(),
      crop_area_ha = double()
    )
  )
  for (tot in list(tz, t0)) {
    out <- whep::spatialize_country_n_to_crops(
      tot,
      sz,
      cp,
      resolution = "grid",
      data = d
    )
    testthat::expect_s3_class(out, "tbl_df")
    testthat::expect_identical(nrow(out), 0L)
    testthat::expect_named(
      out,
      c(
        "lon",
        "lat",
        "area_code",
        "year",
        "item_cbs_code",
        "n_t",
        "method_polity_split",
        "method_crop_components"
      )
    )
  }
})

testthat::test_that("spatialize_country_n_to_crops returns clean tbl_df on data.table inputs", {
  t_dt <- data.table::data.table(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    n_t = 100
  )
  s_dt <- data.table::data.table(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 2511L,
    area_share = 1
  )
  out <- whep::spatialize_country_n_to_crops(
    t_dt,
    s_dt,
    NULL,
    resolution = "polity_crop"
  )
  testthat::expect_identical(class(out), c("tbl_df", "tbl", "data.frame"))
  testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(out$n_t, 100)
})

testthat::test_that("NA area_code is caught by cell_polity vintage and off-bucket guards", {
  raw_na <- tibble::tibble(
    lon = c(0.25, 0.25),
    lat = c(50.25, 50.25),
    area_code = c(NA_integer_, 10L),
    polity_frac = c(0.5, 0.5)
  )
  testthat::expect_true(anyNA(whep:::.cell_polity_retired_codes(raw_na)))
  testthat::expect_true(anyNA(whep:::.cell_polity_off_bucket(raw_na)))
  testthat::expect_warning(
    whep:::.warn_cell_polity_off_bucket(raw_na),
    "cannot join"
  )
  pq <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(raw_na, pq)
  testthat::expect_error(
    whep::build_cell_polity(polity_fraction_path = pq),
    class = "whep_stale_cell_polity_grid"
  )
  bkt <- whep:::.cell_polity_to_bucket(raw_na[1L, ])
  testthat::expect_true(is.na(bkt$grid_area_code))
})

testthat::test_that(".n_crop_area_ha excludes Inf and .n_polity_crop_totals rejects infinite n_t", {
  prod <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    item_cbs_code = c(2511L, 2807L),
    unit = "ha",
    value = c(Inf, 100)
  )
  sh <- whep:::.n_crop_area_shares(prod)
  testthat::expect_identical(sh$item_cbs_code, 2807L)
  testthat::expect_equal(sh$area_share, 1)
  testthat::expect_true(all(is.finite(sh$area_share)))

  tot_inf <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    n_t = Inf
  )
  testthat::expect_error(
    whep:::.n_polity_crop_totals(tot_inf, sh),
    class = "whep_invalid_n_total"
  )
})
