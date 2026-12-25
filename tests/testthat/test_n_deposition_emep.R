# ---- read_emep_deposition() --------------------------------------------

# Write a tiny EMEP-style yearly NetCDF on the 0.1-degree grid covering the
# 0.5-degree blocks centred at (0.25, 0.25) and (0.75, 0.25): 10 x 5 fine
# cells. Each component is filled with its own constant, so a wrong component
# choice or a missing one changes the result.
.emep_fixture_file <- function(dir, year, emis_year = year, fills = NULL) {
  testthat::skip_if_not_installed("ncdf4")
  fills <- fills %||%
    c(
      DDEP_RDN_m2Grid = 100,
      WDEP_RDN = 200,
      DDEP_OXN_m2Grid = 30,
      WDEP_OXN = 70,
      DDEP_RDN_m2Seminat = 9999
    )
  lon <- seq(0.05, 0.95, by = 0.1)
  lat <- seq(0.05, 0.45, by = 0.1)
  dim_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon)
  dim_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat)
  vars <- lapply(names(fills), \(v) {
    ncdf4::ncvar_def(v, "mgN/m2", list(dim_lon, dim_lat), missval = -1e20)
  })
  path <- file.path(
    dir,
    sprintf("EMEP01_rv5.6_year.%dmet_%demis_rep2025.nc", year, emis_year)
  )
  nc <- ncdf4::nc_create(path, vars)
  purrr::walk2(vars, fills, \(v, f) {
    vals <- matrix(f, nrow = length(lon), ncol = length(lat))
    # One fine cell of the first block differs, so a sum and a mean of the 25
    # disagree.
    vals[1, 1] <- 2 * f
    ncdf4::ncvar_put(nc, v, vals)
  })
  ncdf4::nc_close(nc)
  path
}

testthat::test_that("read_emep_deposition averages 25 fine cells per block", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  .emep_fixture_file(dir, 2000L)

  out <- whep::read_emep_deposition("nhx", emep_dir = dir) |>
    dplyr::arrange(.data$lon)

  testthat::expect_equal(out$lon, c(0.25, 0.75))
  testthat::expect_equal(out$lat, c(0.25, 0.25))
  testthat::expect_equal(out$year, c(2000L, 2000L))
  # NHx is dry + wet reduced N, the grid-average dry term only: 100 + 200 =
  # 300 mgN/m2 = 3 kg N/ha; the first block holds one doubled fine cell, so
  # its mean is (24 * 300 + 600) / 25 = 312 mgN/m2.
  testthat::expect_equal(out$deposition_kgn_ha, c(3.12, 3))
})

testthat::test_that("read_emep_deposition reads oxidised N for noy", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  .emep_fixture_file(dir, 2000L)

  out <- whep::read_emep_deposition("noy", emep_dir = dir) |>
    dplyr::arrange(.data$lon)

  # 30 + 70 = 100 mgN/m2 = 1 kg N/ha; first block (24 * 100 + 200) / 25.
  testthat::expect_equal(out$deposition_kgn_ha, c(1.04, 1))
})

testthat::test_that("read_emep_deposition takes the year from the file", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  .emep_fixture_file(dir, 1990L)
  .emep_fixture_file(dir, 1991L)
  # A met year paired with another emission year is not a trend-run file.
  .emep_fixture_file(dir, 1992L, emis_year = 2000L)
  file.create(file.path(
    dir,
    "EMEP01_rv5.6_year.1993met_1993emis_rep2025.nc.part"
  ))

  all_years <- whep::read_emep_deposition("nhx", emep_dir = dir)
  one_year <- whep::read_emep_deposition("nhx", emep_dir = dir, years = 1991L)
  none <- whep::read_emep_deposition("nhx", emep_dir = dir, years = 1850L)

  testthat::expect_setequal(unique(all_years$year), c(1990L, 1991L))
  testthat::expect_equal(unique(one_year$year), 1991L)
  testthat::expect_equal(nrow(none), 0L)
  testthat::expect_named(
    none,
    c("lon", "lat", "year", "deposition_kgn_ha"),
    ignore.order = TRUE
  )
})

testthat::test_that("read_emep_deposition aborts without a directory", {
  withr::local_envvar(WHEP_EMEP_DIR = "")
  testthat::expect_error(
    whep::read_emep_deposition("nhx"),
    "WHEP_EMEP_DIR"
  )
})

testthat::test_that("read_emep_deposition example fixture is schema-complete", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::read_emep_deposition(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c("lon", "lat", "year", "deposition_kgn_ha")
  )
})

# ---- correct_n_deposition() --------------------------------------------

# Two countries, one cell each, both 100,000 ha. Country 79 is corrected,
# country 351 is outside `area_codes`. HaNi is flat at 10 t; EMEP falls from
# 20 to 10 t across 1990-1992, the shape whep#1121 measured. 1980 has HaNi
# only, so it lies outside the overlap.
.ndc_cells <- function() {
  tibble::tribble(
    ~lon, ~lat, ~area_code, ~polity_frac, ~cell_area_ha,
    0.25, 0.25, 79L, 1, 100000,
    10.25, 0.25, 351L, 1, 100000
  )
}

.ndc_hani <- function() {
  tidyr::expand_grid(
    tibble::tibble(lon = c(0.25, 10.25), lat = 0.25),
    year = c(1980L, 1990L, 1991L, 1992L)
  ) |>
    dplyr::mutate(value_g = 1e7, method_deposition = "hani")
}

# kg N/ha giving 20, 15 and 10 t over 100,000 ha.
.ndc_emep <- function() {
  tidyr::expand_grid(
    tibble::tibble(lon = c(0.25, 10.25), lat = 0.25),
    tibble::tibble(
      year = c(1990L, 1991L, 1992L),
      deposition_kgn_ha = c(0.2, 0.15, 0.1)
    )
  )
}

.ndc_run <- function(...) {
  whep::correct_n_deposition(
    hani = .ndc_hani(),
    emep = .ndc_emep(),
    cell_polity = .ndc_cells(),
    area_codes = 79L,
    ...
  )
}

.ndc_mass <- function(out, lon, years) {
  out |>
    dplyr::filter(.data$lon == !!lon, .data$year %in% years) |>
    dplyr::arrange(.data$year) |>
    dplyr::pull("value_g")
}

testthat::test_that("correct_n_deposition imposes EMEP's trajectory", {
  testthat::skip_if_not_installed("pointblank")
  out <- .ndc_run(reference_years = 1992L)

  # Anchored on 1992, EMEP is 2x and 1.5x its 1992 level in 1990 and 1991
  # while HaNi is flat, so HaNi is scaled by exactly those ratios.
  testthat::expect_equal(
    .ndc_mass(out, 0.25, 1990:1992),
    c(2e7, 1.5e7, 1e7)
  )
  pointblank::expect_col_vals_in_set(
    dplyr::filter(out, .data$lon == 0.25, .data$year >= 1990L),
    "method_deposition",
    "hani_emep_trend"
  )
})

testthat::test_that("correct_n_deposition keeps HaNi's reference-period level", {
  reference <- 1990:1992
  out <- .ndc_run(reference_years = reference)

  corrected <- mean(.ndc_mass(out, 0.25, reference))
  original <- mean(.ndc_mass(.ndc_hani(), 0.25, reference))
  testthat::expect_equal(corrected, original)
  # ... and EMEP's level (15 t mean) is NOT imposed: only its shape is.
  testthat::expect_equal(.ndc_mass(out, 0.25, 1990L), 1e7 * 20 / 15)
})

testthat::test_that("correct_n_deposition does not read a level gap as a trend", {
  testthat::skip_if_not_installed("pointblank")
  # EMEP a constant 3x HaNi, as a coastal cell reads when HaNi books land only
  # and EMEP the whole cell: no trend difference, so nothing moves.
  emep <- .ndc_emep() |> dplyr::mutate(deposition_kgn_ha = 0.3)
  out <- whep::correct_n_deposition(
    hani = .ndc_hani(),
    emep = emep,
    cell_polity = .ndc_cells(),
    reference_years = 1990:1992,
    area_codes = 79L
  )

  testthat::expect_equal(out$value_g, .ndc_hani()$value_g)
  pointblank::expect_col_vals_equal(
    dplyr::filter(out, .data$lon == 0.25, .data$year >= 1990L),
    "deposition_correction",
    1
  )
})

testthat::test_that("correct_n_deposition can lower a year as well as raise one", {
  # HaNi above EMEP's trajectory in one year, as in 2011-2013: a year-resolved
  # factor lowers that year while raising another.
  hani <- .ndc_hani() |>
    dplyr::mutate(
      value_g = dplyr::if_else(.data$year == 1991L, 2e7, .data$value_g)
    )
  out <- whep::correct_n_deposition(
    hani = hani,
    emep = .ndc_emep(),
    cell_polity = .ndc_cells(),
    reference_years = 1992L,
    area_codes = 79L
  )

  factors <- out |>
    dplyr::filter(.data$lon == 0.25, .data$year %in% c(1990L, 1991L)) |>
    dplyr::arrange(.data$year) |>
    dplyr::pull("deposition_correction")
  testthat::expect_gt(factors[[1]], 1)
  testthat::expect_lt(factors[[2]], 1)
})

testthat::test_that("correct_n_deposition leaves rows without a reference alone", {
  testthat::skip_if_not_installed("pointblank")
  out <- .ndc_run(reference_years = 1992L)

  untouched <- dplyr::filter(
    out,
    .data$lon == 10.25 | .data$year == 1980L
  )
  # Outside the corrected countries, and before EMEP starts: returned as
  # read, still stamped "hani", with a declared factor of one.
  testthat::expect_equal(nrow(untouched), 5L)
  pointblank::expect_col_vals_equal(untouched, "value_g", 1e7)
  pointblank::expect_col_vals_in_set(untouched, "method_deposition", "hani")
  pointblank::expect_col_vals_equal(untouched, "deposition_correction", 1)
  testthat::expect_equal(nrow(out), nrow(.ndc_hani()))
})

testthat::test_that("correct_n_deposition counts a border cell once", {
  # The cell is 60% country 79 and 40% country 80: it joins 79's totals once,
  # not both countries' at its full mass.
  cells <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~polity_frac, ~cell_area_ha,
    0.25, 0.25, 79L, 0.6, 100000,
    0.25, 0.25, 80L, 0.4, 100000
  )
  hani <- dplyr::filter(.ndc_hani(), .data$lon == 0.25)
  out <- whep::correct_n_deposition(
    hani = hani,
    emep = .ndc_emep(),
    cell_polity = cells,
    reference_years = 1992L,
    area_codes = c(79L, 80L)
  )

  testthat::expect_equal(nrow(out), nrow(hani))
  testthat::expect_equal(.ndc_mass(out, 0.25, 1990L), 2e7)
})

testthat::test_that("correct_n_deposition defaults to the EMEP core countries", {
  cells <- .ndc_cells()
  out <- whep::correct_n_deposition(
    hani = .ndc_hani(),
    emep = .ndc_emep(),
    cell_polity = cells,
    reference_years = 1992L
  )

  # Germany (79) is a core country, China (351) is at the domain edge.
  stamps <- out |>
    dplyr::filter(.data$year == 1990L) |>
    dplyr::arrange(.data$lon) |>
    dplyr::pull("method_deposition")
  testthat::expect_equal(stamps, c("hani_emep_trend", "hani"))
})

testthat::test_that("correct_n_deposition method none returns HaNi as read", {
  testthat::skip_if_not_installed("pointblank")
  out <- .ndc_run(method = "none")

  testthat::expect_equal(out$value_g, .ndc_hani()$value_g)
  pointblank::expect_col_vals_in_set(out, "method_deposition", "hani")
})

testthat::test_that("correct_n_deposition refuses a field that is not HaNi", {
  hani <- .ndc_hani() |> dplyr::mutate(method_deposition = "hani_emep_trend")
  testthat::expect_error(
    whep::correct_n_deposition(
      hani = hani,
      emep = .ndc_emep(),
      cell_polity = .ndc_cells(),
      reference_years = 1992L
    ),
    class = "whep_deposition_not_hani"
  )
  testthat::expect_error(
    whep::correct_n_deposition(
      hani = dplyr::select(.ndc_hani(), -"method_deposition"),
      emep = .ndc_emep(),
      cell_polity = .ndc_cells(),
      reference_years = 1992L
    ),
    class = "whep_deposition_not_hani"
  )
})

testthat::test_that("correct_n_deposition refuses an incomplete reference", {
  # 2019 is outside both fixtures: anchoring on it would be anchoring on
  # nothing.
  testthat::expect_error(
    .ndc_run(reference_years = 1992:2019),
    class = "whep_deposition_reference"
  )
  # An EMEP field on a grid HaNi does not share matches no cell at all.
  shifted <- .ndc_emep() |> dplyr::mutate(lon = .data$lon + 180)
  testthat::expect_error(
    whep::correct_n_deposition(
      hani = .ndc_hani(),
      emep = shifted,
      cell_polity = .ndc_cells(),
      reference_years = 1992L,
      area_codes = 79L
    ),
    class = "whep_deposition_reference"
  )
})

testthat::test_that("correct_n_deposition refuses an EMEP field that is empty", {
  vacuous <- .ndc_emep() |> dplyr::mutate(deposition_kgn_ha = 0)
  hani <- .ndc_hani()

  expect_supplied_guard(
    # The method moves nothing when EMEP is proportional to HaNi in every
    # year (a level gap, not a trend), and an all-zero field is proportional
    # to anything -- so without the guard an absent EMEP would read as "HaNi's
    # trend is already right".
    identity = vacuous |>
      dplyr::inner_join(hani, by = c("lon", "lat", "year")) |>
      dplyr::mutate(ratio = .data$deposition_kgn_ha / .data$value_g) |>
      dplyr::pull("ratio") |>
      dplyr::n_distinct() ==
      1L,
    guard = whep::correct_n_deposition(
      hani = hani,
      emep = vacuous,
      cell_polity = .ndc_cells(),
      reference_years = 1992L,
      area_codes = 79L
    )
  )
})

testthat::test_that("a corrected field keeps its stamp through build_n_deposition", {
  nhx <- .ndc_run(reference_years = 1992L)
  noy <- .ndc_run(reference_years = 1992L)

  out <- whep::build_n_deposition(
    data = list(
      nhx = dplyr::select(nhx, -"deposition_correction"),
      noy = dplyr::select(noy, -"deposition_correction"),
      cell_polity = .ndc_cells()
    ),
    years = 1990L
  )

  stamps <- out |>
    dplyr::distinct(.data$area_code, .data$method_deposition) |>
    dplyr::arrange(.data$area_code)
  testthat::expect_equal(stamps$method_deposition, c("hani_emep_trend", "hani"))
})

testthat::test_that("correct_n_deposition example runs", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::correct_n_deposition(
    hani = whep::read_n_deposition(example = TRUE),
    emep = whep::read_emep_deposition(example = TRUE),
    cell_polity = tibble::tribble(
      ~lon, ~lat, ~area_code, ~polity_frac, ~cell_area_ha,
      -0.25, -0.25, 79L, 1, 300000
    ),
    reference_years = 2020L
  )
  pointblank::expect_col_vals_equal(out, "deposition_correction", 1)
  pointblank::expect_col_vals_in_set(
    out,
    "method_deposition",
    "hani_emep_trend"
  )
})

testthat::test_that("EMEP core membership derives from polity_regions with full parity", {
  emep_iso <- whep:::.emep_core_iso3()
  emep_pols <- whep:::.emep_core_polities()

  testthat::expect_identical(length(emep_iso), 39L)
  testthat::expect_gt(length(emep_pols), 300L)
  testthat::expect_true("ESP-1800-2025" %in% emep_pols)
  testthat::expect_false("BRA-1909-2025" %in% emep_pols)
  testthat::expect_true(all(
    emep_pols %in%
      whep::polity_regions$polity_code[whep::polity_regions$iso3c %in% emep_iso]
  ))
})

testthat::test_that("correct_n_deposition runs natively on polity_code with parity", {
  cells_pol <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~polity_frac, ~cell_area_ha,
    0.25, 0.25, "DEU-1990-2025", 1, 100000,
    10.25, 0.25, "CHN-1949-2025", 1, 100000
  )
  testthat::expect_false("area_code" %in% names(cells_pol))

  legacy_default <- whep::correct_n_deposition(
    hani = .ndc_hani(),
    emep = .ndc_emep(),
    cell_polity = .ndc_cells(),
    reference_years = 1992L
  )
  pol_default <- whep::correct_n_deposition(
    hani = .ndc_hani(),
    emep = .ndc_emep(),
    cell_polity = cells_pol,
    reference_years = 1992L
  )
  pol_named <- whep::correct_n_deposition(
    hani = .ndc_hani(),
    emep = .ndc_emep(),
    cell_polity = cells_pol,
    reference_years = 1992L,
    area_codes = "DEU-1990-2025"
  )
  pol_legacy_arg <- whep::correct_n_deposition(
    hani = .ndc_hani(),
    emep = .ndc_emep(),
    cell_polity = cells_pol,
    reference_years = 1992L,
    area_codes = 79L
  )
  pol_rep <- whep::correct_n_deposition(
    hani = .ndc_hani(),
    emep = .ndc_emep(),
    cell_polity = dplyr::rename(
      cells_pol,
      reporting_polity_code = "polity_code"
    ),
    reference_years = 1992L
  )

  testthat::expect_identical(pol_default, legacy_default)
  testthat::expect_identical(pol_named, legacy_default)
  testthat::expect_identical(pol_legacy_arg, legacy_default)
  testthat::expect_identical(pol_rep, legacy_default)

  # Border cell winner-take-all on pure polity_code
  border_pol <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~polity_frac, ~cell_area_ha,
    0.25, 0.25, "DEU-1990-2025", 0.6, 100000,
    0.25, 0.25, "BIH-1992-2025", 0.4, 100000
  )
  hani_one <- dplyr::filter(.ndc_hani(), .data$lon == 0.25)
  out_border <- whep::correct_n_deposition(
    hani = hani_one,
    emep = .ndc_emep(),
    cell_polity = border_pol,
    reference_years = 1992L
  )
  testthat::expect_equal(.ndc_mass(out_border, 0.25, 1990L), 2e7)

  # Incomplete reference year aborts cleanly on pure polity_code
  testthat::expect_error(
    whep::correct_n_deposition(
      hani = .ndc_hani(),
      emep = .ndc_emep(),
      cell_polity = cells_pol,
      reference_years = 1992:2019
    ),
    class = "whep_deposition_reference"
  )
})

testthat::test_that("read_emep_deposition handles partial-NA and all-NA 5x5 blocks", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  lon <- seq(0.05, 0.95, by = 0.1)
  lat <- seq(0.05, 0.45, by = 0.1)
  dim_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon)
  dim_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat)
  v_dry <- ncdf4::ncvar_def(
    "DDEP_RDN_m2Grid",
    "mgN/m2",
    list(dim_lon, dim_lat),
    missval = -1e20
  )
  v_wet <- ncdf4::ncvar_def(
    "WDEP_RDN",
    "mgN/m2",
    list(dim_lon, dim_lat),
    missval = -1e20
  )
  path <- file.path(dir, "EMEP01_rv5.6_year.2005met_2005emis_rep2025.nc")
  nc <- ncdf4::nc_create(path, list(v_dry, v_wet))
  dry_m <- matrix(100, nrow = length(lon), ncol = length(lat))
  wet_m <- matrix(200, nrow = length(lon), ncol = length(lat))
  # Entire second 5x5 block missing; 5 cells of first block missing
  dry_m[6:10, ] <- NA_real_
  wet_m[6:10, ] <- NA_real_
  dry_m[1:5, 1] <- NA_real_
  ncdf4::ncvar_put(nc, v_dry, dry_m)
  ncdf4::ncvar_put(nc, v_wet, wet_m)
  ncdf4::nc_close(nc)

  out <- whep::read_emep_deposition("nhx", emep_dir = dir)
  testthat::expect_identical(nrow(out), 1L)
  testthat::expect_equal(out$lon, 0.25)
  testthat::expect_equal(out$deposition_kgn_ha, 3)
  testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))
})

testthat::test_that("correct_n_deposition handles empty helpers, ties/NA fracs, DT immutability, and access", {
  # Empty inputs for internal helpers and method = "none"
  empty_hani <- tibble::tibble(
    lon = double(),
    lat = double(),
    year = integer(),
    value_g = double(),
    method_deposition = character()
  )
  out_none <- whep::correct_n_deposition(
    hani = empty_hani,
    emep = .ndc_emep(),
    cell_polity = .ndc_cells(),
    method = "none"
  )
  testthat::expect_identical(nrow(out_none), 0L)
  testthat::expect_true("deposition_correction" %in% names(out_none))

  empty_cp <- tibble::tibble(
    lon = double(),
    lat = double(),
    polity_code = character(),
    polity_frac = double(),
    cell_area_ha = double()
  )
  testthat::expect_identical(
    nrow(whep:::.ndc_cells(empty_cp, "DEU-1990-2025")),
    0L
  )

  # Tie-breaking (first wins) and NA polity_frac (non-NA beats NA)
  tie_cp <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~polity_frac, ~cell_area_ha,
    0.25, 0.25, "DEU-1990-2025", 0.5,          100000,
    0.25, 0.25, "FRA-1919-2025", 0.5,          100000,
    1.25, 0.25, "FRA-1919-2025", NA_real_,     100000,
    1.25, 0.25, "DEU-1990-2025", 0.2,          100000
  )
  picked <- whep:::.ndc_cells(tie_cp, c("DEU-1990-2025", "FRA-1919-2025"))
  testthat::expect_identical(
    picked$polity_code,
    c("DEU-1990-2025", "DEU-1990-2025")
  )

  # Caller data.table immutability (both methods) and zero .internal.selfref
  hani_dt <- data.table::as.data.table(.ndc_hani())
  emep_dt <- data.table::as.data.table(.ndc_emep())
  cells_dt <- data.table::as.data.table(.ndc_cells())
  h_snap <- data.table::copy(hani_dt)
  e_snap <- data.table::copy(emep_dt)
  c_snap <- data.table::copy(cells_dt)

  out_emep <- whep::correct_n_deposition(
    hani = hani_dt,
    emep = emep_dt,
    cell_polity = cells_dt,
    reference_years = 1992L,
    area_codes = 79L
  )
  out_m_none <- whep::correct_n_deposition(
    hani = hani_dt,
    emep = emep_dt,
    cell_polity = cells_dt,
    method = "none"
  )
  testthat::expect_identical(hani_dt, h_snap)
  testthat::expect_identical(emep_dt, e_snap)
  testthat::expect_identical(cells_dt, c_snap)
  testthat::expect_null(attr(out_emep, ".internal.selfref", exact = TRUE))
  testthat::expect_null(attr(out_m_none, ".internal.selfref", exact = TRUE))

  data.table::set(hani_dt, i = 1L, j = "value_g", value = -999)
  testthat::expect_equal(out_m_none$value_g[[1L]], 1e7)

  # Restricted provenance propagates on both methods
  hani_res <- whep::whep_carry_access(
    .ndc_hani(),
    tibble::tibble(data_access = "restricted")
  )
  res_trend <- whep::correct_n_deposition(
    hani = hani_res,
    emep = .ndc_emep(),
    cell_polity = .ndc_cells(),
    reference_years = 1992L,
    area_codes = 79L
  )
  res_none <- whep::correct_n_deposition(
    hani = hani_res,
    emep = .ndc_emep(),
    cell_polity = .ndc_cells(),
    method = "none"
  )
  testthat::expect_identical(whep::whep_data_access(res_trend), "restricted")
  testthat::expect_identical(whep::whep_data_access(res_none), "restricted")
})

# ---- Offline invariants & edge cases ----------------------------------------

testthat::test_that("read_emep_deposition preserves 2D block alignment across negative longitudes and edge files", {
  testthat::skip_if_not_installed("ncdf4")

  # Invalid species aborts via arg_match.
  testthat::expect_error(
    whep::read_emep_deposition(species = "sox"),
    class = "rlang_error"
  )

  # Empty directory returns 0-row schema with exact column types.
  empty_dir <- withr::local_tempdir()
  out_empty <- whep::read_emep_deposition("nhx", emep_dir = empty_dir)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_identical(typeof(out_empty$lon), "double")
  testthat::expect_identical(typeof(out_empty$lat), "double")
  testthat::expect_identical(typeof(out_empty$year), "integer")
  testthat::expect_identical(typeof(out_empty$deposition_kgn_ha), "double")

  # 2x2 blocks across negative longitudes (-0.75, -0.25) x (40.25, 40.75) with
  # four distinct asymmetric means so any lon/lat transpose bug fails loudly.
  dir_2x2 <- withr::local_tempdir()
  lon_v <- seq(-0.95, -0.05, by = 0.1)
  lat_v <- seq(40.05, 40.95, by = 0.1)
  d_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon_v)
  d_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat_v)
  v_dry <- ncdf4::ncvar_def(
    "DDEP_RDN_m2Grid",
    "mgN/m2",
    list(d_lon, d_lat),
    missval = -1e20
  )
  v_wet <- ncdf4::ncvar_def(
    "WDEP_RDN",
    "mgN/m2",
    list(d_lon, d_lat),
    missval = -1e20
  )
  v_wat <- ncdf4::ncvar_def(
    "DDEP_RDN_m2Water_D",
    "mgN/m2",
    list(d_lon, d_lat),
    missval = -1e20
  )
  p_2001 <- file.path(dir_2x2, "EMEP01_rv5.6_year.2001met_2001emis_rep2025.nc")
  nc <- ncdf4::nc_create(p_2001, list(v_dry, v_wet, v_wat))
  m_dry <- matrix(0, nrow = 10L, ncol = 10L)
  m_dry[seq_len(5L), seq_len(5L)] <- 100
  m_dry[seq.int(6L, 10L), seq_len(5L)] <- 200
  m_dry[seq_len(5L), seq.int(6L, 10L)] <- 300
  m_dry[seq.int(6L, 10L), seq.int(6L, 10L)] <- 400
  m_wet <- matrix(50, nrow = 10L, ncol = 10L)
  ncdf4::ncvar_put(nc, v_dry, m_dry)
  ncdf4::ncvar_put(nc, v_wet, m_wet)
  ncdf4::ncvar_put(nc, v_wat, matrix(8888, nrow = 10L, ncol = 10L))
  ncdf4::nc_close(nc)

  withr::local_envvar(WHEP_EMEP_DIR = dir_2x2)
  out_2x2 <- whep::read_emep_deposition("nhx") |>
    dplyr::arrange(.data$lat, .data$lon)
  testthat::expect_equal(out_2x2$lon, c(-0.75, -0.25, -0.75, -0.25))
  testthat::expect_equal(out_2x2$lat, c(40.25, 40.25, 40.75, 40.75))
  testthat::expect_equal(out_2x2$deposition_kgn_ha, c(1.5, 2.5, 3.5, 4.5))
  testthat::expect_equal(
    mean(out_2x2$deposition_kgn_ha),
    mean(m_dry + m_wet) * 0.01
  )
  testthat::expect_null(attr(out_2x2, ".internal.selfref", exact = TRUE))

  # Partial-overlap years filter and empty years vector.
  out_sub <- whep::read_emep_deposition(
    "nhx",
    emep_dir = dir_2x2,
    years = c(2001L, 2009L)
  )
  testthat::expect_identical(unique(out_sub$year), 2001L)
  out_zero_yr <- whep::read_emep_deposition(
    "nhx",
    emep_dir = dir_2x2,
    years = integer(0)
  )
  testthat::expect_identical(nrow(out_zero_yr), 0L)

  # All-NA NetCDF file returns 0-row schema cleanly.
  na_dir <- withr::local_tempdir()
  p_na <- file.path(na_dir, "EMEP01_rv5.6_year.2002met_2002emis_rep2025.nc")
  nc_na <- ncdf4::nc_create(p_na, list(v_dry, v_wet))
  ncdf4::ncvar_put(nc_na, v_dry, matrix(NA_real_, nrow = 10L, ncol = 10L))
  ncdf4::ncvar_put(nc_na, v_wet, matrix(NA_real_, nrow = 10L, ncol = 10L))
  ncdf4::nc_close(nc_na)
  out_na <- whep::read_emep_deposition("nhx", emep_dir = na_dir)
  testthat::expect_identical(nrow(out_na), 0L)
  testthat::expect_named(out_na, c("lon", "lat", "year", "deposition_kgn_ha"))

  # Single 5x5 block NetCDF works cleanly (1x1 rowsum boundary).
  one_dir <- withr::local_tempdir()
  d_lon1 <- ncdf4::ncdim_def("lon", "degrees_east", seq(0.05, 0.45, by = 0.1))
  d_lat1 <- ncdf4::ncdim_def("lat", "degrees_north", seq(0.05, 0.45, by = 0.1))
  v_d1 <- ncdf4::ncvar_def(
    "DDEP_RDN_m2Grid",
    "mgN/m2",
    list(d_lon1, d_lat1),
    missval = -1e20
  )
  v_w1 <- ncdf4::ncvar_def(
    "WDEP_RDN",
    "mgN/m2",
    list(d_lon1, d_lat1),
    missval = -1e20
  )
  p_one <- file.path(one_dir, "EMEP01_rv5.6_year.2003met_2003emis_rep2025.nc")
  nc1 <- ncdf4::nc_create(p_one, list(v_d1, v_w1))
  ncdf4::ncvar_put(nc1, v_d1, matrix(120, nrow = 5L, ncol = 5L))
  ncdf4::ncvar_put(nc1, v_w1, matrix(80, nrow = 5L, ncol = 5L))
  ncdf4::nc_close(nc1)
  out_one <- whep::read_emep_deposition("nhx", emep_dir = one_dir)
  testthat::expect_identical(nrow(out_one), 1L)
  testthat::expect_equal(out_one$deposition_kgn_ha, 2)
})

testthat::test_that("correct_n_deposition satisfies multi-cell conservation, share, scale, and independence invariants", {
  # Two multi-cell corrected countries (DEU: 2 cells, FRA: 2 cells) + CHN
  # uncorrected, across 4 years with 2 reference years (1992-1993).
  cells <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~polity_frac, ~cell_area_ha,
    0.25, 0.25, "DEU-1990-2025", 1,            100000,
    0.75, 0.25, "DEU-1990-2025", 1,            200000,
    2.25, 0.25, "FRA-1919-2025", 1,            150000,
    2.75, 0.25, "FRA-1919-2025", 1,             50000,
    9.25, 0.25, "CHN-1949-2025", 1,            100000
  )
  hani <- tibble::tribble(
    ~lon, ~lat, ~year, ~value_g,
    0.25, 0.25, 1990L, 1.0e7,
    0.75, 0.25, 1990L, 3.0e7,
    0.25, 0.25, 1991L, 1.2e7,
    0.75, 0.25, 1991L, 2.8e7,
    0.25, 0.25, 1992L, 0.8e7,
    0.75, 0.25, 1992L, 2.4e7,
    0.25, 0.25, 1993L, 1.5e7,
    0.75, 0.25, 1993L, 1.5e7,
    2.25, 0.25, 1990L, 4.0e7,
    2.75, 0.25, 1990L, 1.0e7,
    2.25, 0.25, 1991L, 3.5e7,
    2.75, 0.25, 1991L, 1.5e7,
    2.25, 0.25, 1992L, 3.0e7,
    2.75, 0.25, 1992L, 1.0e7,
    2.25, 0.25, 1993L, 2.0e7,
    2.75, 0.25, 1993L, 2.0e7,
    9.25, 0.25, 1990L, 5.0e7,
    9.25, 0.25, 1992L, 5.0e7,
    9.25, 0.25, 1993L, 5.0e7
  ) |>
    dplyr::mutate(method_deposition = "hani")

  emep <- tibble::tribble(
    ~lon, ~lat, ~year, ~deposition_kgn_ha,
    0.25, 0.25, 1990L, 0.40,
    0.75, 0.25, 1990L, 0.25,
    0.25, 0.25, 1991L, 0.30,
    0.75, 0.25, 1991L, 0.20,
    0.25, 0.25, 1992L, 0.20,
    0.75, 0.25, 1992L, 0.15,
    0.25, 0.25, 1993L, 0.16,
    0.75, 0.25, 1993L, 0.12,
    2.25, 0.25, 1990L, 0.50,
    2.75, 0.25, 1990L, 0.60,
    2.25, 0.25, 1991L, 0.45,
    2.75, 0.25, 1991L, 0.55,
    2.25, 0.25, 1992L, 0.30,
    2.75, 0.25, 1992L, 0.35,
    2.25, 0.25, 1993L, 0.25,
    2.75, 0.25, 1993L, 0.30,
    9.25, 0.25, 1990L, 0.90,
    9.25, 0.25, 1992L, 0.10,
    9.25, 0.25, 1993L, 0.10
  )

  ref_yrs <- c(1992L, 1993L)
  out <- whep::correct_n_deposition(
    hani = hani,
    emep = emep,
    cell_polity = cells,
    reference_years = ref_yrs
  )

  testthat::expect_true(all(out$value_g > 0))
  testthat::expect_true(all(out$deposition_correction > 0))

  joined <- out |>
    dplyr::left_join(cells, by = c("lon", "lat")) |>
    dplyr::left_join(
      dplyr::rename(hani, hani_orig = "value_g") |>
        dplyr::select("lon", "lat", "year", "hani_orig"),
      by = c("lon", "lat", "year")
    ) |>
    dplyr::left_join(emep, by = c("lon", "lat", "year"))

  # 1 & 2: Per-country reference mean conservation & EMEP trajectory fidelity.
  by_cy <- joined |>
    dplyr::filter(.data$polity_code %in% c("DEU-1990-2025", "FRA-1919-2025")) |>
    dplyr::summarise(
      corr_g = sum(.data$value_g),
      hani_g = sum(.data$hani_orig),
      emep_g = sum(.data$deposition_kgn_ha * .data$cell_area_ha * 1000),
      .by = c("polity_code", "year")
    )
  for (pol in c("DEU-1990-2025", "FRA-1919-2025")) {
    sub <- dplyr::filter(by_cy, .data$polity_code == !!pol)
    in_ref <- sub$year %in% ref_yrs
    testthat::expect_equal(mean(sub$corr_g[in_ref]), mean(sub$hani_g[in_ref]))
    testthat::expect_equal(
      sub$corr_g / mean(sub$corr_g[in_ref]),
      sub$emep_g / mean(sub$emep_g[in_ref])
    )
  }

  # 3: Within-country cell spatial shares are invariant in every year.
  shares <- joined |>
    dplyr::filter(.data$polity_code %in% c("DEU-1990-2025", "FRA-1919-2025")) |>
    dplyr::mutate(
      share_before = .data$hani_orig / sum(.data$hani_orig),
      share_after = .data$value_g / sum(.data$value_g),
      .by = c("polity_code", "year")
    )
  testthat::expect_equal(shares$share_after, shares$share_before)

  # 4: EMEP multiplicative scale invariance.
  emep_7x <- dplyr::mutate(
    emep,
    deposition_kgn_ha = .data$deposition_kgn_ha * 7.3
  )
  out_e7 <- whep::correct_n_deposition(
    hani = hani,
    emep = emep_7x,
    cell_polity = cells,
    reference_years = ref_yrs
  )
  testthat::expect_equal(out_e7$value_g, out$value_g)
  testthat::expect_equal(
    out_e7$deposition_correction,
    out$deposition_correction
  )

  # 5: HaNi multiplicative scale invariance.
  hani_4x <- dplyr::mutate(hani, value_g = .data$value_g * 4.5)
  out_h4 <- whep::correct_n_deposition(
    hani = hani_4x,
    emep = emep,
    cell_polity = cells,
    reference_years = ref_yrs
  )
  testthat::expect_equal(out_h4$value_g, out$value_g * 4.5)
  testthat::expect_equal(
    out_h4$deposition_correction,
    out$deposition_correction
  )

  # 6: Cross-country independence (perturbing DEU EMEP never moves FRA).
  emep_pert <- dplyr::mutate(
    emep,
    deposition_kgn_ha = dplyr::if_else(
      .data$lon < 1 & .data$year == 1990L,
      .data$deposition_kgn_ha * 5,
      .data$deposition_kgn_ha
    )
  )
  out_pert <- whep::correct_n_deposition(
    hani = hani,
    emep = emep_pert,
    cell_polity = cells,
    reference_years = ref_yrs
  )
  fra_orig <- dplyr::filter(out, .data$lon %in% c(2.25, 2.75))
  fra_pert <- dplyr::filter(out_pert, .data$lon %in% c(2.25, 2.75))
  testthat::expect_identical(fra_pert, fra_orig)
})

testthat::test_that("correct_n_deposition handles invalid args, zero/NA cells, provenance, and fallback helpers", {
  # Invalid method aborts via arg_match.
  testthat::expect_error(
    .ndc_run(method = "ratio"),
    class = "rlang_error"
  )

  # NA or mixed method_deposition aborts with whep_deposition_not_hani.
  hani_na_m <- .ndc_hani()
  hani_na_m$method_deposition[[1L]] <- NA_character_
  testthat::expect_error(
    whep::correct_n_deposition(
      hani = hani_na_m,
      emep = .ndc_emep(),
      cell_polity = .ndc_cells(),
      reference_years = 1992L,
      area_codes = 79L
    ),
    class = "whep_deposition_not_hani"
  )

  # 0-row EMEP aborts with whep_deposition_reference; all-NA EMEP aborts with
  # whep_absent_input.
  testthat::expect_error(
    whep::correct_n_deposition(
      hani = .ndc_hani(),
      emep = .ndc_emep()[0L, ],
      cell_polity = .ndc_cells(),
      reference_years = 1992L,
      area_codes = 79L
    ),
    class = "whep_deposition_reference"
  )
  testthat::expect_error(
    whep::correct_n_deposition(
      hani = .ndc_hani(),
      emep = dplyr::mutate(.ndc_emep(), deposition_kgn_ha = NA_real_),
      cell_polity = .ndc_cells(),
      reference_years = 1992L,
      area_codes = 79L
    ),
    class = "whep_absent_input"
  )

  # 0-row HaNi under method = "emep_trend" aborts with whep_deposition_reference.
  testthat::expect_error(
    whep::correct_n_deposition(
      hani = .ndc_hani()[0L, ],
      emep = .ndc_emep(),
      cell_polity = .ndc_cells(),
      reference_years = 1992L,
      area_codes = 79L
    ),
    class = "whep_deposition_reference"
  )

  # Single-row, single-year input returns exact correction == 1.
  h1 <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 1992L,
    value_g = 1e7,
    method_deposition = "hani"
  )
  e1 <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 1992L,
    deposition_kgn_ha = 0.2
  )
  c1 <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "DEU-1990-2025",
    polity_frac = 1,
    cell_area_ha = 100000
  )
  out1 <- whep::correct_n_deposition(
    hani = h1,
    emep = e1,
    cell_polity = c1,
    reference_years = 1992L,
    area_codes = c("DEU-1990-2025", NA_character_)
  )
  testthat::expect_equal(out1$deposition_correction, 1)
  testthat::expect_equal(out1$value_g, 1e7)
  testthat::expect_identical(out1$method_deposition, "hani_emep_trend")

  # Zero and NA HaNi cells inside a corrected country keep 0 and NA after scaling.
  c2 <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~polity_frac, ~cell_area_ha,
    0.25, 0.25, "DEU-1990-2025", 1,            100000,
    0.75, 0.25, "DEU-1990-2025", 1,            100000,
    1.25, 0.25, "DEU-1990-2025", 1,            100000
  )
  h_edge <- tibble::tribble(
    ~lon, ~lat, ~year, ~value_g,
    0.25, 0.25, 1990L, 1e7,
    0.75, 0.25, 1990L, 0,
    1.25, 0.25, 1990L, NA_real_,
    0.25, 0.25, 1992L, 1e7,
    0.75, 0.25, 1992L, 0,
    1.25, 0.25, 1992L, NA_real_
  ) |>
    dplyr::mutate(method_deposition = "hani")
  e_edge <- tibble::tribble(
    ~lon, ~lat, ~year, ~deposition_kgn_ha,
    0.25, 0.25, 1990L, 0.2,
    0.75, 0.25, 1990L, 0.2,
    1.25, 0.25, 1990L, 0.2,
    0.25, 0.25, 1992L, 0.1,
    0.75, 0.25, 1992L, 0.1,
    1.25, 0.25, 1992L, 0.1
  )
  out_edge <- whep::correct_n_deposition(
    hani = h_edge,
    emep = e_edge,
    cell_polity = c2,
    reference_years = 1992L
  )
  y90 <- dplyr::filter(out_edge, .data$year == 1990L) |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(y90$deposition_correction, c(2, 2, 2))
  testthat::expect_equal(y90$value_g[[1L]], 2e7)
  testthat::expect_equal(y90$value_g[[2L]], 0)
  testthat::expect_true(is.na(y90$value_g[[3L]]))

  # Border cell whose winning polity is outside target list stays untouched.
  border_out <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~polity_frac, ~cell_area_ha,
    0.25, 0.25, "CHN-1949-2025", 0.7,          100000,
    0.25, 0.25, "DEU-1990-2025", 0.3,          100000,
    0.75, 0.25, "DEU-1990-2025", 1.0,          100000
  )
  h_b <- tibble::tribble(
    ~lon, ~lat, ~year, ~value_g, ~method_deposition,
    0.25, 0.25, 1990L, 1e7,      "hani",
    0.75, 0.25, 1990L, 1e7,      "hani",
    0.25, 0.25, 1992L, 1e7,      "hani",
    0.75, 0.25, 1992L, 1e7,      "hani"
  )
  out_b <- whep::correct_n_deposition(
    hani = h_b,
    emep = dplyr::filter(e_edge, .data$lon <= 0.75),
    cell_polity = border_out,
    reference_years = 1992L
  )
  testthat::expect_identical(
    out_b$method_deposition[out_b$lon == 0.25],
    c("hani", "hani")
  )
  testthat::expect_equal(
    out_b$deposition_correction[out_b$lon == 0.25],
    c(1, 1)
  )

  # Restricted provenance propagates from emep alone and from cell_polity alone.
  e1_res <- whep::whep_carry_access(
    e1,
    tibble::tibble(data_access = "restricted")
  )
  c1_res <- whep::whep_carry_access(
    c1,
    tibble::tibble(data_access = "restricted")
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep::correct_n_deposition(h1, e1_res, c1, reference_years = 1992L)
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep::correct_n_deposition(h1, e1, c1_res, reference_years = 1992L)
    ),
    "restricted"
  )

  # Fallback helper paths return clean tibbles with no .internal.selfref.
  testthat::expect_null(
    whep:::.ndc_match_cells(0.25, 0.25, double(), double())
  )
  testthat::expect_null(
    whep:::.ndc_match_cells(0.25, 0.25, c(0.25, 0.25), c(0.25, 0.25))
  )
  tot_fb <- whep:::.ndc_country_totals(h1, dplyr::bind_rows(e1_res, e1_res), c1)
  testthat::expect_identical(whep::whep_data_access(tot_fb), "restricted")
  testthat::expect_null(attr(tot_fb, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(tot_fb$hani_g, 2e7)

  fac_dup <- tibble::tibble(
    polity_code = c("DEU-1990-2025", "DEU-1990-2025"),
    year = c(1992L, 1992L),
    deposition_correction = c(2, 2)
  ) |>
    whep::whep_carry_access(tibble::tibble(data_access = "restricted"))
  app_fb <- whep:::.ndc_apply(h1, c1, fac_dup)
  testthat::expect_identical(whep::whep_data_access(app_fb), "restricted")
  testthat::expect_null(attr(app_fb, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(app_fb$value_g, c(2e7, 2e7))
})

# ---- Regression tests for mechanical fixes ----------------------------------

testthat::test_that("read_emep_deposition aborts cleanly on a non-existent directory", {
  testthat::skip_if_not_installed("ncdf4")
  missing_dir <- file.path(withr::local_tempdir(), "no_such_emep_dir")

  testthat::expect_error(
    whep::read_emep_deposition("nhx", emep_dir = missing_dir),
    "does not exist"
  )

  withr::local_envvar(WHEP_EMEP_DIR = missing_dir)
  testthat::expect_error(
    whep::read_emep_deposition("nhx"),
    "does not exist"
  )
})

testthat::test_that("correct_n_deposition rejects empty or NA reference_years without warnings", {
  h <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 1992L,
    value_g = 1e7,
    method_deposition = "hani"
  )
  e <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 1992L,
    deposition_kgn_ha = 0.1
  )
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "DEU-1990-2025",
    polity_frac = 1,
    cell_area_ha = 1e5
  )

  for (bad_ref in list(integer(0), NA_integer_, c(1992L, NA_integer_))) {
    testthat::expect_no_warning(
      err <- testthat::expect_error(
        whep::correct_n_deposition(h, e, cp, reference_years = bad_ref),
        class = "whep_deposition_reference"
      )
    )
    testthat::expect_false(grepl("Inf", conditionMessage(err)))
  }
})

testthat::test_that(".ndc_apply fallback path preserves caller polity_code identically to fast path", {
  h <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 1992L,
    value_g = 1e7,
    method_deposition = "hani",
    polity_code = "ORIG"
  )
  c_uniq <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "DEU-1990-2025",
    cell_area_ha = 1e5
  )
  c_dup <- dplyr::bind_rows(c_uniq, c_uniq)
  f <- tibble::tibble(
    polity_code = "DEU-1990-2025",
    year = 1992L,
    deposition_correction = 2
  )

  out_fast <- whep:::.ndc_apply(h, c_uniq, f)
  out_fb <- whep:::.ndc_apply(h, c_dup, f)

  testthat::expect_identical(out_fast$polity_code, "ORIG")
  testthat::expect_identical(out_fb$polity_code, c("ORIG", "ORIG"))
  testthat::expect_equal(out_fb$value_g, c(2e7, 2e7))
  testthat::expect_identical(
    out_fb$method_deposition,
    c("hani_emep_trend", "hani_emep_trend")
  )
  testthat::expect_equal(out_fb$deposition_correction, c(2, 2))
  testthat::expect_named(out_fb, names(out_fast))
  testthat::expect_null(attr(out_fb, ".internal.selfref", exact = TRUE))
})

testthat::test_that("correct_n_deposition validates required columns in hani, emep, and cell_polity", {
  h <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 1992L,
    value_g = 1e7,
    method_deposition = "hani"
  )
  e <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 1992L,
    deposition_kgn_ha = 0.1
  )
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "DEU-1990-2025",
    polity_frac = 1,
    cell_area_ha = 1e5
  )

  err_frac <- testthat::expect_error(
    whep::correct_n_deposition(
      h,
      e,
      dplyr::select(cp, -"polity_frac"),
      reference_years = 1992L
    ),
    "Missing columns.*polity_frac"
  )
  testthat::expect_false(inherits(err_frac, "whep_deposition_reference"))

  err_area <- testthat::expect_error(
    whep::correct_n_deposition(
      h,
      e,
      dplyr::select(cp, -"cell_area_ha"),
      reference_years = 1992L
    ),
    "Missing columns.*cell_area_ha"
  )
  testthat::expect_false(inherits(err_area, "whep_deposition_reference"))

  err_pol <- testthat::expect_error(
    whep::correct_n_deposition(
      h,
      e,
      dplyr::select(cp, -"polity_code"),
      reference_years = 1992L
    ),
    "Missing columns.*polity_code"
  )
  testthat::expect_false(inherits(err_pol, "whep_deposition_reference"))

  err_val <- testthat::expect_error(
    whep::correct_n_deposition(
      dplyr::select(h, -"value_g"),
      e,
      cp,
      reference_years = 1992L
    ),
    "Missing columns.*value_g"
  )
  testthat::expect_false(inherits(err_val, "whep_deposition_reference"))

  testthat::expect_error(
    whep::correct_n_deposition(
      h,
      dplyr::select(e, -"lon"),
      cp,
      reference_years = 1992L
    ),
    "Missing columns.*lon"
  )
})
