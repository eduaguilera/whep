# test_livestock_climate.R ----------------------------------------------------

# A four-cell, 35-year stand-in for the CRU record. Two cells sit either side of
# the 18 degC Temperate/Warm cut and one below the 10 degC Cool cut, and the
# series warms with time so a held climatology is distinguishable from any
# single measured year.
.mat_fixture <- function(years = 1901:1935) {
  tidyr::expand_grid(
    lon = c(34.25, 34.75),
    lat = c(-0.25, 0.25),
    year = years
  ) |>
    dplyr::mutate(
      mean_annual_temp_c = 9 +
        (lon - 34.25) * 18 +
        (lat + 0.25) * 4 +
        (year - 1901) * 0.1
    )
}

# build_cell_climate_zone -----------------------------------------------------

testthat::test_that("measured years are labelled as measured", {
  testthat::skip_if_not_installed("pointblank")
  result <- whep::build_cell_climate_zone(
    years = c(1901L, 1935L),
    data = .mat_fixture()
  )

  result |>
    pointblank::expect_col_exists(
      c(
        "lon",
        "lat",
        "year",
        "mean_annual_temp_c",
        "climate_zone",
        "method_climate_zone"
      )
    )
  testthat::expect_setequal(result$year, c(1901L, 1935L))
  testthat::expect_true(all(result$method_climate_zone == "cru_ts_annual"))
})

testthat::test_that("years before the record hold the 30-year climatology", {
  result <- whep::build_cell_climate_zone(
    years = c(1851L, 1900L),
    data = .mat_fixture()
  )

  testthat::expect_true(
    all(result$method_climate_zone == "climatology_1901_1930")
  )
  # Every backcast year carries the same value: the climatology is held, not
  # extrapolated.
  spread <- result |>
    dplyr::summarise(
      n_values = dplyr::n_distinct(mean_annual_temp_c),
      .by = c(lon, lat)
    )
  testthat::expect_true(all(spread$n_values == 1L))
})

testthat::test_that("a backcast label is never a measured label", {
  result <- whep::build_cell_climate_zone(
    years = c(1880L, 1910L),
    data = .mat_fixture()
  )

  labels <- result |>
    dplyr::distinct(year, method_climate_zone)
  testthat::expect_equal(
    labels$method_climate_zone[labels$year == 1880L],
    "climatology_1901_1930"
  )
  testthat::expect_equal(
    labels$method_climate_zone[labels$year == 1910L],
    "cru_ts_annual"
  )
})

testthat::test_that("the held climatology is the window mean, not one year", {
  fixture <- .mat_fixture()
  result <- whep::build_cell_climate_zone(years = 1890L, data = fixture)

  expected <- fixture |>
    dplyr::filter(year %in% 1901:1930) |>
    dplyr::summarise(mat = mean(mean_annual_temp_c), .by = c(lon, lat))
  joined <- dplyr::inner_join(result, expected, by = c("lon", "lat"))

  testthat::expect_equal(joined$mean_annual_temp_c, joined$mat)
})

testthat::test_that("years after the record hold the closing climatology", {
  result <- whep::build_cell_climate_zone(
    years = 2023L,
    data = .mat_fixture()
  )

  testthat::expect_true(
    all(result$method_climate_zone == "climatology_1906_1935")
  )
})

testthat::test_that("an interior hole in the record aborts", {
  gapped <- .mat_fixture(c(1901:1910, 1912:1935))

  testthat::expect_error(
    whep::build_cell_climate_zone(years = 1911L, data = gapped),
    "no data for"
  )
})

testthat::test_that("a missing temperature aborts rather than losing a cell", {
  broken <- .mat_fixture() |>
    dplyr::mutate(
      mean_annual_temp_c = dplyr::if_else(
        lon == 34.25 & year == 1905L,
        NA_real_,
        mean_annual_temp_c
      )
    )

  testthat::expect_error(
    whep::build_cell_climate_zone(years = 1905L, data = broken),
    "missing"
  )
})

testthat::test_that("zones use the IPCC cuts, not the guessed 15/25 ones", {
  # 10 and 18 degC are the Cool/Temperate and Temperate/Warm boundaries
  # (IPCC 2006 Vol.4 Ch.3), both closed on the left of the next class.
  edges <- tibble::tribble(
    ~lon,   ~lat, ~year, ~mean_annual_temp_c,
    0.25,  0.25, 2000L,                 9.9,
    0.75,  0.25, 2000L,                10.0,
    1.25,  0.25, 2000L,                10.1,
    1.75,  0.25, 2000L,                18.0,
    2.25,  0.25, 2000L,                18.1
  )

  result <- whep::build_cell_climate_zone(years = 2000L, data = edges)

  testthat::expect_equal(
    result$climate_zone,
    c("Cool", "Cool", "Temperate", "Temperate", "Warm")
  )
})

testthat::test_that("every zone emitted exists in climate_mcf", {
  result <- whep::build_cell_climate_zone(
    years = c(1890L, 1910L),
    data = .mat_fixture()
  )

  testthat::expect_true(
    all(result$climate_zone %in% whep::climate_mcf$climate_zone)
  )
})

testthat::test_that("the example fixture matches the documented contract", {
  testthat::skip_if_not_installed("pointblank")
  result <- whep::build_cell_climate_zone(example = TRUE)

  result |>
    pointblank::expect_col_exists(
      c(
        "lon",
        "lat",
        "year",
        "mean_annual_temp_c",
        "climate_zone",
        "method_climate_zone"
      )
    )
  result |>
    pointblank::expect_col_vals_in_set(
      "climate_zone",
      c("Cool", "Temperate", "Warm")
    )
  testthat::expect_true(
    any(startsWith(result$method_climate_zone, "climatology_"))
  )
})

# build_cell_climate_zone, reading NetCDF -------------------------------------

# Three land cells, 1901-1904, whose monthly temperatures are a constant plus a
# month offset that sums to zero over the year plus a 0.2 degC/year trend, so
# each cell's annual mean is known without running the reader: cell 2 = 5 degC
# (Cool), cell 3 = 14 degC (Temperate), cell 4 = 22 degC (Warm), each plus
# 0.2 * (year - 1901). Cell 1 is ocean.
.golden_tmp <- function(cell, year, month) {
  c(NA, 5, 14, 22)[cell] + (month - 6.5) + 0.2 * (year - 1901)
}

testthat::test_that("the NetCDF path returns the golden zone table", {
  cube <- .cru_annual_cube("tmp", .golden_tmp)

  result <- whep::build_cell_climate_zone(
    years = c(1899L, 1902L, 2010L),
    cru_dir = cube$dir
  )

  expected <- tibble::tribble(
    ~lon,     ~lat,   ~year, ~mean_annual_temp_c, ~climate_zone, ~method_climate_zone,
    -179.75, -89.25, 1899L,               14.3,  "Temperate", "climatology_1901_1904",
    -179.25, -89.75, 1899L,                5.3,       "Cool", "climatology_1901_1904",
    -179.25, -89.25, 1899L,               22.3,       "Warm", "climatology_1901_1904",
    -179.75, -89.25, 1902L,               14.2,  "Temperate",         "cru_ts_annual",
    -179.25, -89.75, 1902L,                5.2,       "Cool",         "cru_ts_annual",
    -179.25, -89.25, 1902L,               22.2,       "Warm",         "cru_ts_annual",
    -179.75, -89.25, 2010L,               14.3,  "Temperate", "climatology_1901_1904",
    -179.25, -89.75, 2010L,                5.3,       "Cool", "climatology_1901_1904",
    -179.25, -89.25, 2010L,               22.3,       "Warm", "climatology_1901_1904"
  )
  # NetCDF stores single precision, so values are compared to 1e-6.
  testthat::expect_equal(result, expected, tolerance = 1e-6)
  # The reader works in data.table; the result must not carry its pointer out.
  testthat::expect_null(attr(result, ".internal.selfref"))
})

testthat::test_that("a cell short of twelve months is dropped with a warning", {
  holes <- tibble::tibble(cell = 4L, year = 1902L, month = 1L)
  cube <- .cru_annual_cube("tmp", .golden_tmp, holes = holes)

  testthat::expect_warning(
    result <- whep::build_cell_climate_zone(years = 1902L, cru_dir = cube$dir),
    "Dropping 1 cell with fewer than 12 CRU months in 1902"
  )

  testthat::expect_equal(nrow(result), 2L)
  testthat::expect_setequal(result$climate_zone, c("Temperate", "Cool"))
})

# .cru_annual -----------------------------------------------------------------

# Days per month, written out here rather than taken from the package so the
# conversions below are checked against an independent calendar.
.days_common <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
.days_leap <- c(31, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)

testthat::test_that("tmp reduces to the mean of the twelve monthly values", {
  cube <- .cru_annual_cube("tmp", .golden_tmp)

  result <- whep:::.cru_annual(cube$dir, c(1901L, 1903L), "tmp") |>
    dplyr::arrange(year, lon, lat)

  testthat::expect_named(
    result,
    c("lon", "lat", "year", "mean_annual_temp_c")
  )
  # Cell order by (year, lon, lat): cell 3, cell 2, cell 4.
  testthat::expect_equal(
    result$mean_annual_temp_c,
    rep(c(14, 5, 22), 2) + rep(c(0, 0.4), each = 3),
    tolerance = 1e-6
  )
})

testthat::test_that("pre is summed over the year, not averaged", {
  # mm/month: 10 * cell + month, plus 1 mm per month per year after 1901.
  cube <- .cru_annual_cube(
    "pre",
    \(cell, year, month) 10 * cell + month + (year - 1901)
  )

  result <- whep:::.cru_annual(cube$dir, 1902L, "pre") |>
    dplyr::arrange(lon, lat)

  testthat::expect_named(result, c("lon", "lat", "year", "annual_precip_mm"))
  # Cell 3, cell 2, cell 4: 12 * 10 * cell + (1 + ... + 12) + 12 * 1.
  testthat::expect_equal(
    result$annual_precip_mm,
    120 * c(3, 2, 4) + 78 + 12
  )
})

testthat::test_that("pet is a daily rate scaled by the days of each month", {
  # mm/day: cell * month, so neither a plain sum nor mean * 365 reproduces it.
  cube <- .cru_annual_cube(
    "pet",
    \(cell, year, month) cell * month,
    years = 1903:1904
  )

  result <- whep:::.cru_annual(cube$dir, c(1903L, 1904L), "pet") |>
    dplyr::filter(lon == -179.25, lat == -89.75)

  testthat::expect_named(result, c("lon", "lat", "year", "annual_pet_mm"))
  # Cell 2 at (lon[2], lat[1]). 1903 is a common year, 1904 a leap year.
  testthat::expect_equal(
    result$annual_pet_mm,
    c(2 * sum(1:12 * .days_common), 2 * sum(1:12 * .days_leap))
  )
})

testthat::test_that("frs is the sum of monthly frost days and keeps zeros", {
  monthly <- c(20, 15, 10, 5, 0, 0, 0, 0, 0, 5, 10, 15)
  cube <- .cru_annual_cube(
    "frs",
    \(cell, year, month) c(NA, 1, 0, 2)[cell] * monthly[month]
  )

  result <- whep:::.cru_annual(cube$dir, 1902L, "frs") |>
    dplyr::arrange(lon, lat)

  testthat::expect_named(result, c("lon", "lat", "year", "annual_frost_days"))
  # Cell 3 has no frost at all: a measured zero, not a dropped or NA cell.
  testthat::expect_equal(result$annual_frost_days, c(0, 80, 160))
  testthat::expect_false(anyNA(result$annual_frost_days))
})

testthat::test_that("an unknown CRU variable aborts before any file is read", {
  cube <- .cru_annual_cube("tmp", .golden_tmp)

  testthat::expect_error(
    whep:::.cru_annual(cube$dir, 1902L, "tmx"),
    "must be one of"
  )
  testthat::expect_error(
    whep:::.cru_annual(cube$dir, 1902L, "wet"),
    class = "rlang_error"
  )
})

testthat::test_that("a variable file without the requested year aborts", {
  dir <- withr::local_tempdir()
  .cru_annual_cube("tmp", .golden_tmp, years = 1901:1904, dir = dir)
  .cru_annual_cube(
    "pre",
    \(cell, year, month) cell,
    years = 1901:1903,
    dir = dir
  )

  testthat::expect_equal(whep:::.cru_covered_years(dir, "pre"), 1901:1903)
  testthat::expect_error(
    whep:::.cru_annual(dir, 1904L, "pre"),
    "no time steps"
  )
})

testthat::test_that("only the requested years' slabs are read", {
  cube <- .cru_annual_cube("pre", \(cell, year, month) cell)
  reads <- new.env()
  reads$n <- 0L
  slice <- whep:::.cru_slice_to_long
  testthat::local_mocked_bindings(
    .cru_slice_to_long = function(...) {
      reads$n <- reads$n + 1L
      slice(...)
    }
  )

  whep:::.cru_annual(cube$dir, 1902L, "pre")

  testthat::expect_equal(reads$n, 12L)
})

# The climatology fill, for the variables other than temperature --------------

testthat::test_that("held climatologies carry every annual variable", {
  dir <- withr::local_tempdir()
  .cru_annual_cube(
    "pre",
    \(cell, year, month) 10 * cell + (year - 1901),
    dir = dir
  )
  .cru_annual_cube("frs", \(cell, year, month) cell * (year - 1900), dir = dir)
  covered <- whep:::.cru_covered_years(dir, "pre")
  plan <- whep:::.climate_year_plan(c(1850L, 1902L), covered)
  annual <- dplyr::inner_join(
    whep:::.cru_annual(dir, plan$read_years, "pre"),
    whep:::.cru_annual(dir, plan$read_years, "frs"),
    by = c("lon", "lat", "year")
  )

  result <- whep:::.assemble_cell_climate(annual, plan) |>
    dplyr::filter(lon == -179.25, lat == -89.75)

  testthat::expect_named(
    result,
    c(
      "lon",
      "lat",
      "year",
      "annual_precip_mm",
      "annual_frost_days",
      "climate_record"
    )
  )
  testthat::expect_equal(result$year, c(1850L, 1902L))
  testthat::expect_equal(
    result$climate_record,
    c("climatology_1901_1904", "cru_ts_annual")
  )
  # Cell 2. Precipitation sums 12 months of 20 + (year - 1901) per year; frost
  # days sum 12 months of 2 * (year - 1900). The held row is the mean of the
  # four annual values, the measured row is 1902 itself.
  testthat::expect_equal(
    result$annual_precip_mm,
    c(mean(12 * (20 + 0:3)), 12 * (20 + 1))
  )
  testthat::expect_equal(
    result$annual_frost_days,
    c(mean(12 * 2 * (1:4)), 12 * 2 * 2)
  )
})

# .climate_zone_from_mat ------------------------------------------------------

testthat::test_that("the shared zone helper is reused, not forked", {
  testthat::expect_equal(
    whep:::.climate_zone_from_mat(c(-5, 10, 18, 30, NA)),
    c("Cool", "Cool", "Temperate", "Warm", NA)
  )
})

testthat::test_that("build_cell_climate_zone preserves data.table and access", {
  mat <- .mat_fixture()
  ref <- whep::build_cell_climate_zone(
    years = c(1899L, 1905L, 1940L),
    data = mat
  )

  mat_dt <- data.table::as.data.table(mat)
  snap <- serialize(mat_dt, NULL)
  out_dt <- whep::build_cell_climate_zone(
    years = c(1899L, 1905L, 1940L),
    data = mat_dt
  )
  testthat::expect_identical(serialize(mat_dt, NULL), snap)
  testthat::expect_identical(out_dt, ref)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))

  mat_res <- whep::whep_carry_access(
    dplyr::mutate(mat, data_access = "restricted")
  )
  out_res <- whep::build_cell_climate_zone(
    years = c(1899L, 1905L),
    data = mat_res
  )
  testthat::expect_identical(whep::whep_data_access(out_res), "restricted")
  testthat::expect_s3_class(out_res, "whep_restricted_tbl")
})

testthat::test_that("scrambled and irregular grids match aligned climatology", {
  mat <- .mat_fixture()
  ref <- whep::build_cell_climate_zone(
    years = c(1895L, 1902L, 1940L),
    data = mat
  )
  scrambled <- mat[rev(seq_len(nrow(mat))), ]
  out_scram <- whep::build_cell_climate_zone(
    years = c(1895L, 1902L, 1940L),
    data = scrambled
  )
  testthat::expect_equal(out_scram, ref, tolerance = 1e-14)
  testthat::expect_identical(out_scram$climate_zone, ref$climate_zone)

  # Irregular panel: drop one cell in one year so fallback GForce path runs.
  irreg <- mat[!(mat$year == 1901L & mat$lon == 34.25 & mat$lat == -0.25), ]
  out_irreg <- whep::build_cell_climate_zone(years = 1895L, data = irreg)
  testthat::expect_equal(nrow(out_irreg), 4L)
  testthat::expect_null(attr(out_irreg, ".internal.selfref"))
})

testthat::test_that("build_cell_climate_zone obeys temperature monotonicity, shift equivariance, and idempotency", {
  mat <- .mat_fixture(1901:1940)
  req_yrs <- c(1850L, 1901L, 1920L, 1940L, 2025L)
  base_out <- whep::build_cell_climate_zone(years = req_yrs, data = mat)

  # Positive temperature shift shifts MAT by exact +delta and never cools zones.
  delta <- 3.5
  warmed <- dplyr::mutate(
    mat,
    mean_annual_temp_c = .data$mean_annual_temp_c + delta
  )
  warm_out <- whep::build_cell_climate_zone(years = req_yrs, data = warmed)
  zone_rank <- c(Cool = 1L, Temperate = 2L, Warm = 3L)

  testthat::expect_equal(
    warm_out$mean_annual_temp_c,
    base_out$mean_annual_temp_c + delta,
    tolerance = 1e-12
  )
  testthat::expect_true(all(
    zone_rank[warm_out$climate_zone] >= zone_rank[base_out$climate_zone]
  ))

  # Held climatologies lie within each cell's exact 30-year window bounds.
  win_back <- mat |>
    dplyr::filter(.data$year %in% 1901:1930) |>
    dplyr::summarise(
      lo = min(.data$mean_annual_temp_c),
      hi = max(.data$mean_annual_temp_c),
      .by = c("lon", "lat")
    )
  got_back <- dplyr::filter(base_out, .data$year == 1850L) |>
    dplyr::inner_join(win_back, by = c("lon", "lat"))
  testthat::expect_true(all(
    got_back$mean_annual_temp_c >= got_back$lo &
      got_back$mean_annual_temp_c <= got_back$hi
  ))

  # 30-year window isolation: perturbing 1931:1940 leaves 1850 backcast
  # unchanged; perturbing 1901:1910 leaves 2025 forward-hold unchanged.
  mat_tail <- dplyr::mutate(
    mat,
    mean_annual_temp_c = dplyr::if_else(
      .data$year >= 1931L,
      .data$mean_annual_temp_c + 10,
      .data$mean_annual_temp_c
    )
  )
  out_tail <- whep::build_cell_climate_zone(years = 1850L, data = mat_tail)
  testthat::expect_identical(
    out_tail,
    dplyr::filter(base_out, .data$year == 1850L)
  )

  mat_head <- dplyr::mutate(
    mat,
    mean_annual_temp_c = dplyr::if_else(
      .data$year <= 1910L,
      .data$mean_annual_temp_c - 10,
      .data$mean_annual_temp_c
    )
  )
  out_head <- whep::build_cell_climate_zone(years = 2025L, data = mat_head)
  testthat::expect_identical(
    out_head,
    dplyr::filter(base_out, .data$year == 2025L)
  )

  # Idempotency on years = NULL (also confirms extra columns are ignored).
  all_1 <- whep::build_cell_climate_zone(years = NULL, data = mat)
  all_2 <- whep::build_cell_climate_zone(years = NULL, data = all_1)
  testthat::expect_identical(all_2, all_1)
  testthat::expect_setequal(unique(all_1$year), 1901:1940)
  testthat::expect_true(all(all_1$method_climate_zone == "cru_ts_annual"))
})

testthat::test_that("build_cell_climate_zone handles edge inputs, restricted dt, and validation errors", {
  mat <- .mat_fixture(1901:1905)

  # Duplicate and unsorted years collapse to sorted unique years.
  dup_yrs <- whep::build_cell_climate_zone(
    years = c(2020L, 1890L, 1903L, 1903L, 1890L),
    data = mat
  )
  ref_yrs <- whep::build_cell_climate_zone(
    years = c(1890L, 1903L, 2020L),
    data = mat
  )
  testthat::expect_identical(dup_yrs, ref_yrs)

  # Double year column coerces to integer cleanly.
  mat_dbl <- dplyr::mutate(mat, year = as.double(.data$year))
  out_dbl <- whep::build_cell_climate_zone(years = 1902L, data = mat_dbl)
  testthat::expect_true(is.integer(out_dbl$year))

  # Single-cell, single-year table with extreme negative/warm temperatures.
  one_cell <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 1950L,
    mean_annual_temp_c = -45
  )
  out_one <- whep::build_cell_climate_zone(
    years = c(1900L, 1950L, 2000L),
    data = one_cell
  )
  testthat::expect_equal(nrow(out_one), 3L)
  testthat::expect_true(all(out_one$climate_zone == "Cool"))
  testthat::expect_identical(
    out_one$method_climate_zone,
    c("climatology_1950_1950", "cru_ts_annual", "climatology_1950_1950")
  )

  extremes <- tibble::tribble(
    ~lon, ~lat, ~year, ~mean_annual_temp_c,
    0.25, 0.25, 2000L, -50,
    0.75, 0.25, 2000L,   0,
    1.25, 0.25, 2000L,  50
  )
  out_ext <- whep::build_cell_climate_zone(years = 2000L, data = extremes)
  testthat::expect_identical(out_ext$climate_zone, c("Cool", "Cool", "Warm"))

  # Restricted provenance from plain data_access column and whep_restricted_dt.
  mat_r_col <- dplyr::mutate(mat, data_access = "restricted")
  out_r_col <- whep::build_cell_climate_zone(
    years = c(1890L, 1902L),
    data = mat_r_col
  )
  testthat::expect_identical(whep::whep_data_access(out_r_col), "restricted")
  testthat::expect_false("data_access" %in% names(out_r_col))
  testthat::expect_error(
    whep::whep_assert_publishable(out_r_col),
    class = "whep_restricted_publish"
  )

  mat_dt_r <- data.table::as.data.table(mat_r_col) |>
    whep::whep_carry_access()
  snap_dt <- serialize(mat_dt_r, NULL)
  out_dt_r <- whep::build_cell_climate_zone(
    years = c(1890L, 1902L),
    data = mat_dt_r
  )
  testthat::expect_identical(serialize(mat_dt_r, NULL), snap_dt)
  testthat::expect_identical(whep::whep_data_access(out_dt_r), "restricted")
  testthat::expect_s3_class(out_dt_r, "whep_restricted_tbl")
  testthat::expect_null(attr(out_dt_r, ".internal.selfref"))

  # Validation abort branches.
  testthat::expect_error(
    whep::build_cell_climate_zone(years = integer(), data = mat),
    "at least one year"
  )
  testthat::expect_error(
    whep::build_cell_climate_zone(
      years = 1901L,
      data = dplyr::select(mat, -"mean_annual_temp_c")
    ),
    "missing required column"
  )
  mat_nan <- mat
  mat_nan$mean_annual_temp_c[1L] <- NaN
  testthat::expect_error(
    whep::build_cell_climate_zone(years = 1901L, data = mat_nan),
    "missing"
  )
  withr::local_envvar(WHEP_CRU_DIR = "")
  testthat::expect_error(
    whep::build_cell_climate_zone(years = 1901L),
    "WHEP_CRU_DIR"
  )
  empty_dir <- withr::local_tempdir()
  testthat::expect_error(
    whep::build_cell_climate_zone(years = 1901L, cru_dir = empty_dir),
    "No CRU file"
  )
})

testthat::test_that("mocked CRU readers dispatch exact read_years offline", {
  mat <- .mat_fixture(1901:1905)
  calls <- new.env(parent = emptyenv())
  calls$read_years <- NULL
  testthat::local_mocked_bindings(
    .resolve_cru_dir = function(cru_dir) "/mock/cru",
    .cru_covered_years = function(cru_dir, var = "tmp") 1901L:1905L,
    .cru_annual = function(cru_dir, years, var = "tmp") {
      calls$read_years <- years
      dplyr::filter(mat, .data$year %in% years)
    }
  )
  mock_out <- whep::build_cell_climate_zone(years = c(1880L, 1903L, 1940L))
  ref_out <- whep::build_cell_climate_zone(
    years = c(1880L, 1903L, 1940L),
    data = mat
  )
  testthat::expect_identical(calls$read_years, 1901L:1905L)
  testthat::expect_identical(mock_out, ref_out)
})

testthat::test_that("partial-year PET fallback, all-ocean years, version selection, and custom plans work offline", {
  mat <- .mat_fixture(1901:1905)

  # Partial-year PET on a leap year exercises unaligned data.table fallback.
  holes <- tibble::tibble(cell = 4L, year = 1904L, month = 2L)
  cube_pet <- .cru_annual_cube(
    "pet",
    \(cell, year, month) cell * month,
    years = 1903:1904,
    holes = holes
  )
  testthat::expect_warning(
    pet_res <- whep:::.cru_annual(cube_pet$dir, c(1903L, 1904L), "pet"),
    "Dropping 1 cell with fewer than 12 CRU months in 1904"
  )
  cell2_1904 <- pet_res |>
    dplyr::filter(
      .data$year == 1904L,
      .data$lon == -179.25,
      .data$lat == -89.75
    ) |>
    dplyr::pull("annual_pet_mm")
  testthat::expect_equal(cell2_1904, 2 * sum(seq_len(12L) * .days_leap))
  testthat::expect_null(attr(pet_res, ".internal.selfref"))

  # All-ocean year (all cells blanked) returns a 0-row typed tibble cleanly.
  all_holes <- tidyr::expand_grid(cell = 2L:4L, year = 1902L, month = 1L:12L)
  cube_ocean <- .cru_annual_cube(
    "tmp",
    .golden_tmp,
    years = 1901:1902,
    holes = all_holes
  )
  ocean_yr <- whep:::.cru_annual(cube_ocean$dir, 1902L, "tmp")
  testthat::expect_equal(nrow(ocean_yr), 0L)
  testthat::expect_named(
    ocean_yr,
    c("lon", "lat", "year", "mean_annual_temp_c")
  )
  testthat::expect_null(attr(ocean_yr, ".internal.selfref"))

  # .cru_file() selects the newest release lexicographically.
  ver_dir <- withr::local_tempdir()
  old_f <- file.path(ver_dir, "cru_ts4.07.1901.2022.tmp.dat.nc")
  new_f <- file.path(ver_dir, "cru_ts4.09.1901.2024.tmp.dat.nc")
  file.create(old_f)
  file.create(new_f)
  testthat::expect_identical(
    basename(whep:::.cru_file("tmp", ver_dir)),
    "cru_ts4.09.1901.2024.tmp.dat.nc"
  )

  # .clim_assemble_core() handles custom overlapping plans (need_sort) and
  # empty plans while preserving restricted provenance and zero selfref leak.
  mat_r <- whep::whep_carry_access(
    dplyr::mutate(mat, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  plan_ovl <- list(
    measured = 1902L,
    back = 1903L,
    forward = integer(),
    back_window = 1901L:1905L,
    forward_window = 1901L:1905L,
    read_years = 1901L:1905L
  )
  out_ovl <- whep:::.clim_assemble_core(mat_r, plan_ovl, stamp_zone = TRUE)
  testthat::expect_true(all(diff(out_ovl$year) >= 0L))
  testthat::expect_identical(whep::whep_data_access(out_ovl), "restricted")
  testthat::expect_null(attr(out_ovl, ".internal.selfref"))

  plan_empty <- list(
    measured = integer(),
    back = integer(),
    forward = integer(),
    back_window = 1901L:1905L,
    forward_window = 1901L:1905L,
    read_years = integer()
  )
  out_empty <- whep:::.clim_assemble_core(mat_r, plan_empty, stamp_zone = TRUE)
  testthat::expect_equal(nrow(out_empty), 0L)
  testthat::expect_identical(whep::whep_data_access(out_empty), "restricted")
  testthat::expect_null(attr(out_empty, ".internal.selfref"))
})

testthat::test_that("build_cell_climate_zone rejects Inf/-Inf temperatures and coordinates", {
  mat <- .mat_fixture(1901:1905)

  for (bad_v in c(Inf, -Inf)) {
    mat_t <- mat
    mat_t$mean_annual_temp_c[1L] <- bad_v
    testthat::expect_error(
      whep::build_cell_climate_zone(years = c(1890L, 1901L), data = mat_t),
      "non-finite|missing"
    )
    mat_lon <- mat
    mat_lon$lon[1L] <- bad_v
    testthat::expect_error(
      whep::build_cell_climate_zone(years = 1901L, data = mat_lon),
      "finite"
    )
    mat_lat <- mat
    mat_lat$lat[1L] <- bad_v
    testthat::expect_error(
      whep::build_cell_climate_zone(years = 1901L, data = mat_lat),
      "finite"
    )
  }
})

testthat::test_that("build_cell_climate_zone handles 0-row data with zero warnings and provenance", {
  mat0 <- .mat_fixture(1901:1905)[0L, ]

  testthat::expect_no_warning(
    out_null <- whep::build_cell_climate_zone(years = NULL, data = mat0)
  )
  testthat::expect_equal(nrow(out_null), 0L)
  testthat::expect_named(
    out_null,
    c(
      "lon",
      "lat",
      "year",
      "mean_annual_temp_c",
      "climate_zone",
      "method_climate_zone"
    )
  )
  testthat::expect_true(is.integer(out_null$year))

  testthat::expect_no_warning(
    out_req <- whep::build_cell_climate_zone(
      years = c(1890L, 1950L),
      data = mat0
    )
  )
  testthat::expect_identical(out_req, out_null)

  mat0_r <- whep::whep_carry_access(
    dplyr::mutate(.mat_fixture(1901:1905), data_access = "restricted")
  )[0L, ]
  testthat::expect_no_warning(
    out_r <- whep::build_cell_climate_zone(
      years = c(1890L, 1950L),
      data = mat0_r
    )
  )
  testthat::expect_equal(nrow(out_r), 0L)
  testthat::expect_identical(whep::whep_data_access(out_r), "restricted")
  testthat::expect_s3_class(out_r, "whep_restricted_tbl")

  testthat::expect_no_warning(
    plan0 <- whep:::.climate_year_plan(c(1890L, 1950L), integer())
  )
  testthat::expect_identical(plan0$back, integer())
  testthat::expect_identical(plan0$forward, integer())
  testthat::expect_identical(plan0$measured, integer())
  testthat::expect_identical(plan0$read_years, integer())

  testthat::expect_no_warning(
    exp0 <- whep:::.clim_expand_window(
      mat0,
      integer(),
      c(1890L, 1950L),
      "mean_annual_temp_c",
      stamp_zone = TRUE
    )
  )
  testthat::expect_equal(nrow(exp0), 0L)
})

testthat::test_that("build_cell_climate_zone rejects non-numeric columns and invalid years cleanly", {
  mat <- .mat_fixture(1901:1905)

  # CLM-3: non-numeric required columns in data abort cleanly.
  testthat::expect_error(
    whep::build_cell_climate_zone(
      years = 1901L,
      data = dplyr::mutate(mat, mean_annual_temp_c = "hot")
    ),
    "numeric"
  )
  testthat::expect_error(
    whep::build_cell_climate_zone(
      years = 1901L,
      data = dplyr::mutate(mat, lon = as.character(.data$lon))
    ),
    "numeric"
  )
  testthat::expect_error(
    whep::build_cell_climate_zone(
      years = 1901L,
      data = dplyr::mutate(mat, lat = as.character(.data$lat))
    ),
    "numeric"
  )
  testthat::expect_error(
    whep::build_cell_climate_zone(
      years = 1901L,
      data = dplyr::mutate(mat, year = as.character(.data$year))
    ),
    "numeric"
  )

  # CLM-4: invalid years abort without silent NA drop, truncation, or warnings.
  testthat::expect_error(
    whep::build_cell_climate_zone(years = c(1901L, NA_integer_), data = mat)
  )
  testthat::expect_error(
    whep::build_cell_climate_zone(years = 1902.7, data = mat)
  )
  testthat::expect_error(
    whep::build_cell_climate_zone(years = c(1901, Inf), data = mat)
  )
  testthat::expect_error(
    whep::build_cell_climate_zone(years = NaN, data = mat)
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::build_cell_climate_zone(years = "abc", data = mat)
    )
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::build_cell_climate_zone(years = 1e12, data = mat)
    )
  )
})

testthat::test_that("build_cell_climate_zone rejects duplicate keys and missing coordinates or years", {
  mat <- .mat_fixture(1901:1905)

  dup_mat <- dplyr::bind_rows(mat, mat[1L, ])
  testthat::expect_error(
    whep::build_cell_climate_zone(years = 1901L, data = dup_mat),
    "duplicate"
  )

  na_yr <- mat
  na_yr$year[1L] <- NA_integer_
  testthat::expect_error(
    whep::build_cell_climate_zone(years = 1901L, data = na_yr)
  )

  frac_yr <- dplyr::mutate(mat, year = as.double(.data$year))
  frac_yr$year[1L] <- 1901.5
  testthat::expect_error(
    whep::build_cell_climate_zone(years = 1901L, data = frac_yr)
  )

  na_lon <- mat
  na_lon$lon[1L] <- NA_real_
  testthat::expect_error(
    whep::build_cell_climate_zone(years = 1901L, data = na_lon)
  )

  na_lat <- mat
  na_lat$lat[1L] <- NA_real_
  testthat::expect_error(
    whep::build_cell_climate_zone(years = 1901L, data = na_lat)
  )
})

testthat::test_that(".assemble_cell_climate excludes character metadata like data_access and preserves provenance", {
  annual <- .mat_fixture(1901:1905) |>
    dplyr::rename(annual_precip_mm = "mean_annual_temp_c")
  plan <- whep:::.climate_year_plan(c(1890L, 1902L, 1940L), 1901L:1905L)
  ref_aligned <- whep:::.assemble_cell_climate(annual, plan)

  annual_r <- dplyr::mutate(
    annual,
    data_access = "restricted",
    meta_note = "cru_v4"
  )
  out_aligned <- whep:::.assemble_cell_climate(annual_r, plan)
  testthat::expect_identical(whep::whep_data_access(out_aligned), "restricted")
  testthat::expect_s3_class(out_aligned, "whep_restricted_tbl")
  testthat::expect_false("data_access" %in% names(out_aligned))
  testthat::expect_false("meta_note" %in% names(out_aligned))
  testthat::expect_equal(
    out_aligned$annual_precip_mm,
    ref_aligned$annual_precip_mm
  )
  testthat::expect_identical(
    out_aligned$climate_record,
    ref_aligned$climate_record
  )

  # Irregular panel (GForce mean fallback) also succeeds without crashing.
  irreg <- annual[
    !(annual$year == 1901L & annual$lon == 34.25 & annual$lat == -0.25),
  ]
  ref_irreg <- whep:::.assemble_cell_climate(irreg, plan)
  irreg_r <- dplyr::mutate(irreg, data_access = "restricted")
  out_irreg <- whep:::.assemble_cell_climate(irreg_r, plan)
  testthat::expect_identical(whep::whep_data_access(out_irreg), "restricted")
  testthat::expect_s3_class(out_irreg, "whep_restricted_tbl")
  testthat::expect_false("data_access" %in% names(out_irreg))
  testthat::expect_equal(
    out_irreg$annual_precip_mm,
    ref_irreg$annual_precip_mm
  )
})
