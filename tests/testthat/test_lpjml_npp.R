# Build a tiny LPJmL-style annual pft NetCDF (2 lon x 2 lat x n_pft x n_year)
# holding a per-PFT-stand carbon variable plus the NamePFT character variable,
# matching pft_npp.nc / pft_harvestc.nc structure. Returns the dir and shape.
.lpjml_npp_fixture_cube <- function(
  var_name = "NPP",
  file = "pft_npp.nc",
  pft_names = c(
    "tropical broadleaved evergreen tree",
    "Temperate C3 grass",
    "rainfed grassland",
    "irrigated grassland"
  ),
  first_year = 1901L,
  n_year = 2L
) {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  lon <- c(-179.75, -179.25)
  lat <- c(0.25, 0.75)
  n_pft <- length(pft_names)
  dim_lon <- ncdf4::ncdim_def("lon", "degrees_east", lon)
  dim_lat <- ncdf4::ncdim_def("lat", "degrees_north", lat)
  dim_pft <- ncdf4::ncdim_def("npft", "", seq_len(n_pft))
  dim_time <- ncdf4::ncdim_def(
    "time",
    paste0("years since ", first_year, "-1-1"),
    seq_len(n_year) - 1L
  )
  dim_char <- ncdf4::ncdim_def(
    "len",
    "",
    seq_len(max(nchar(pft_names))),
    create_dimvar = FALSE
  )
  var_name_pft <- ncdf4::ncvar_def(
    "NamePFT",
    "",
    list(dim_char, dim_pft),
    prec = "char"
  )
  var <- ncdf4::ncvar_def(
    var_name,
    "gC/m2/yr",
    list(dim_lon, dim_lat, dim_pft, dim_time),
    missval = -9999
  )
  path <- file.path(dir, file)
  nc <- ncdf4::nc_create(path, list(var_name_pft, var))
  # Distinct value per (pft, year) so band selection is checkable: each cell
  # holds the pft band index times one hundred plus the year offset.
  vals <- array(0, dim = c(length(lon), length(lat), n_pft, n_year))
  for (p in seq_len(n_pft)) {
    for (ty in seq_len(n_year)) {
      vals[,, p, ty] <- p * 100 + (ty - 1L)
    }
  }
  ncdf4::ncvar_put(nc, var, vals)
  ncdf4::ncvar_put(nc, var_name_pft, pft_names)
  ncdf4::nc_close(nc)
  list(
    dir = dir,
    file = file,
    n_cells = length(lon) * length(lat),
    n_pft = n_pft,
    pft_names = pft_names
  )
}

testthat::test_that("read_lpjml_npp returns tidy per cell-pft-year rows", {
  testthat::skip_if_not_installed("pointblank")
  cube <- .lpjml_npp_fixture_cube()
  out <- whep::read_lpjml_npp(
    "npp",
    run_dir = cube$dir,
    years = 1901L
  )
  pointblank::expect_col_exists(
    out,
    c("lon", "lat", "year", "npft", "name_pft", "value")
  )
  # 4 cells x 4 pft x 1 year.
  testthat::expect_equal(nrow(out), cube$n_cells * cube$n_pft)
  testthat::expect_setequal(out$name_pft, cube$pft_names)
  testthat::expect_true(all(out$year == 1901L))
})

testthat::test_that("read_lpjml_npp maps each band to the correct name", {
  cube <- .lpjml_npp_fixture_cube()
  out <- whep::read_lpjml_npp("npp", run_dir = cube$dir, years = 1901L)
  # value = pft_index * 100 + 0 for year 1901.
  grass <- out[out$name_pft == "rainfed grassland", ]
  testthat::expect_true(all(grass$npft == 3L))
  testthat::expect_true(all(grass$value == 300))
})

testthat::test_that("read_lpjml_npp reads harvestc from its own file", {
  cube <- .lpjml_npp_fixture_cube(
    var_name = "harvestc",
    file = "pft_harvestc.nc",
    pft_names = c("rainfed grassland", "irrigated grassland")
  )
  out <- whep::read_lpjml_npp("harvestc", run_dir = cube$dir, years = 1901L)
  testthat::expect_setequal(
    out$name_pft,
    c("rainfed grassland", "irrigated grassland")
  )
  testthat::expect_true(all(out$value >= 0))
})

testthat::test_that("read_lpjml_npp years filter keeps only requested years", {
  cube <- .lpjml_npp_fixture_cube(n_year = 3L)
  out <- whep::read_lpjml_npp("npp", run_dir = cube$dir, years = 1902L)
  testthat::expect_true(all(out$year == 1902L))
  # value = pft * 100 + 1 for year 1902.
  g <- out[out$name_pft == "rainfed grassland", ]
  testthat::expect_true(all(g$value == 301))
})

testthat::test_that("read_lpjml_npp keeps its schema for an absent year", {
  cube <- .lpjml_npp_fixture_cube()
  out <- whep::read_lpjml_npp("npp", run_dir = cube$dir, years = 1800L)

  testthat::expect_equal(nrow(out), 0L)
  testthat::expect_identical(
    names(out),
    c("lon", "lat", "year", "npft", "name_pft", "value")
  )
})

testthat::test_that("read_lpjml_npp example returns the documented schema", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::read_lpjml_npp(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c("lon", "lat", "year", "npft", "name_pft", "value")
  )
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_gt(nrow(out), 0L)
})

testthat::test_that("real pft_npp read carries the expected PFT vocabulary", {
  testthat::skip_if_not_installed("ncdf4")
  run_dir <- Sys.getenv("WHEP_LPJML_RUN_DIR")
  testthat::skip_if(
    !nzchar(run_dir) || !dir.exists(run_dir),
    "WHEP_LPJML_RUN_DIR not set or absent"
  )
  testthat::skip_if_not(
    file.exists(file.path(run_dir, "pft_npp.nc")),
    "pft_npp.nc absent"
  )
  out <- whep::read_lpjml_npp("npp", years = 2000L, run_dir = run_dir)
  # 46 PFT bands including the natural grasses and the managed grasslands.
  #
  # It said 43 until 2026-08-31, and passed only because it had been
  # skipping: WHEP_LPJML_RUN_DIR pointed at a run directory that no longer
  # existed. 43 is the LPJmL 5.x band count. Both 6.1.1 runs on disk -- the
  # 1901-2023 socn_diag one and the 1750-2023 pre-industrial one -- carry 46,
  # with identical vocabulary, and all fourteen names in .gn_natural_pfts()
  # resolve in each.
  testthat::expect_true(
    all(
      c(
        "tropical broadleaved evergreen tree",
        "Temperate C3 grass",
        "rainfed grassland",
        "irrigated grassland"
      ) %in%
        out$name_pft
    )
  )
  testthat::expect_equal(length(unique(out$npft)), 46L)
  testthat::expect_true(all(out$year == 2000L))
})

test_that(".lpjml_npp_slice keeps each value at its own cell (#1643)", {
  skip_if_not_installed("ncdf4")
  purrr::walk(c(1L, 2L, 3L), function(n_lat) {
    path <- .test_lpjml_band_file(n_lat = n_lat)
    nc <- ncdf4::nc_open(path)
    on.exit(ncdf4::nc_close(nc))
    out <- whep:::.lpjml_npp_slice(
      nc,
      "depth",
      c("rainfed grassland", "irrigated grassland"),
      1750L,
      1L
    ) |>
      dplyr::filter(npft == 1L)
    expected <- tidyr::expand_grid(
      lat = 0.25 + (seq_len(n_lat) - 1) * 0.5,
      lon = c(0.25, 0.75)
    )
    expect_identical(out$lon, expected$lon)
    expect_identical(out$lat, expected$lat)
    expect_identical(out$value, as.numeric(seq_len(2L * n_lat)))
    expect_identical(unique(out$name_pft), "rainfed grassland")
  })
})

test_that(".lpjml_npp_slice rejects reordered or unrecognized axes (#1643)", {
  skip_if_not_installed("ncdf4")
  layouts <- list(
    list(c("lat", "lon", "pft", "time"), 2L),
    list(c("lat", "lon", "pft", "time"), 3L),
    list(c("lon", "lat", "time", "pft"), 2L),
    list(c("lon", "lat", "time"), 2L),
    list(c("x", "lat", "pft", "time"), 2L)
  )
  purrr::walk(layouts, function(l) {
    path <- .test_lpjml_band_file(l[[1]], n_lat = l[[2]])
    nc <- ncdf4::nc_open(path)
    on.exit(ncdf4::nc_close(nc))
    expect_error(
      whep:::.lpjml_npp_slice(nc, "depth", c("a", "b"), 1750L, 1L),
      class = "whep_lpjml_band_dimensions"
    )
  })
})

# ---- mechanical invariant regressions ---------------------------------------

testthat::test_that("read_lpjml_npp never leaks data.table .internal.selfref", {
  cube <- .lpjml_npp_fixture_cube()
  out_nc <- whep::read_lpjml_npp("npp", run_dir = cube$dir, years = 1901L)
  testthat::expect_false(".internal.selfref" %in% names(attributes(out_nc)))

  dt <- data.table::data.table(
    lon = 0.25,
    lat = 0.25,
    year = 2000L,
    npft = 1L,
    name_pft = "grass",
    value = 100
  )
  out_dt <- whep::read_lpjml_npp(data = dt)
  testthat::expect_false(".internal.selfref" %in% names(attributes(out_dt)))
  testthat::expect_s3_class(out_dt, "tbl_df")
})

testthat::test_that("read_lpjml_npp keeps restricted provenance & ungroups", {
  upstream <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  base_tbl <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(0.25, 0.25),
    year = c(2000L, 2001L),
    npft = c(1L, 1L),
    name_pft = c("a", "a"),
    value = c(10, 20)
  )
  res_dt <- whep::whep_carry_access(
    data.table::as.data.table(base_tbl),
    upstream
  )
  out_dt <- whep::read_lpjml_npp(data = res_dt, years = 2000L)
  testthat::expect_s3_class(out_dt, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_dt), "restricted")
  testthat::expect_false(".internal.selfref" %in% names(attributes(out_dt)))

  out_dt_empty <- whep::read_lpjml_npp(data = res_dt, years = 1999L)
  testthat::expect_identical(nrow(out_dt_empty), 0L)
  testthat::expect_s3_class(out_dt_empty, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_dt_empty), "restricted")
  testthat::expect_false(
    ".internal.selfref" %in% names(attributes(out_dt_empty))
  )

  res_df <- as.data.frame(base_tbl)
  attr(res_df, "whep_access") <- "restricted"
  out_df <- whep::read_lpjml_npp(data = res_df, years = 2000L)
  testthat::expect_s3_class(out_df, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_df), "restricted")

  res_grp <- whep::whep_carry_access(
    dplyr::group_by(base_tbl, name_pft),
    upstream
  )
  out_grp <- whep::read_lpjml_npp(data = res_grp, years = 2000L)
  testthat::expect_false(dplyr::is_grouped_df(out_grp))
  testthat::expect_s3_class(out_grp, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_grp), "restricted")
})

testthat::test_that("read_lpjml_npp validates data type and required columns", {
  testthat::expect_error(
    whep::read_lpjml_npp(data = 1:3),
    "data frame|data"
  )
  testthat::expect_error(
    whep::read_lpjml_npp(data = tibble::tibble(lon = 0.25, lat = 0.25)),
    "year|column|missing"
  )
})

testthat::test_that("read_lpjml_npp guards ncdf4 before run_dir resolution", {
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  testthat::local_mocked_bindings(
    check_installed = function(pkg, ...) {
      cli::cli_abort("Stubbed missing Suggests.", class = "whep_npp_sg_stub")
    },
    .package = "rlang"
  )
  testthat::expect_error(
    whep::read_lpjml_npp("npp"),
    class = "whep_npp_sg_stub"
  )
  testthat::expect_error(
    whep:::.lpjml_npp_names(list()),
    class = "whep_npp_sg_stub"
  )
  testthat::expect_error(
    whep:::.lpjml_npp_slice(list(), "NPP", "a", 1901L, 1L),
    class = "whep_npp_sg_stub"
  )

  # example = TRUE and supplied data must not require ncdf4.
  testthat::expect_s3_class(whep::read_lpjml_npp(example = TRUE), "tbl_df")
  d <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 2000L,
    npft = 1L,
    name_pft = "grass",
    value = 50
  )
  testthat::expect_identical(nrow(whep::read_lpjml_npp(data = d)), 1L)
})

testthat::test_that("npp slice checks band count, int year, trimmed names", {
  testthat::skip_if_not_installed("ncdf4")
  path <- .test_lpjml_band_file(n_lat = 2L)
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  # Wrong length of names_pft must abort instead of truncating or crashing in C.
  testthat::expect_error(
    whep:::.lpjml_npp_slice(nc, "depth", "only_one", 1750L, 1L),
    "band|NamePFT|names_pft"
  )
  testthat::expect_error(
    whep:::.lpjml_npp_slice(nc, "depth", c("a", "b", "c"), 1750L, 1L),
    "band|NamePFT|names_pft"
  )
  # Out-of-bounds time_index aborts cleanly.
  testthat::expect_error(
    whep:::.lpjml_npp_slice(nc, "depth", c("a", "b"), 1750L, 5L),
    "time_index|time"
  )

  # Double first_year / time_index still produces integer year.
  out <- whep:::.lpjml_npp_slice(nc, "depth", c("a", "b"), 1750, 1)
  testthat::expect_type(out$year, "integer")
  testthat::expect_identical(unique(out$year), 1750L)

  # Padded NamePFT strings are trimmed.
  cube <- .lpjml_npp_fixture_cube(
    pft_names = c("  rainfed grassland  ", "irrigated grassland   ")
  )
  read_pad <- whep::read_lpjml_npp("npp", run_dir = cube$dir, years = 1901L)
  testthat::expect_setequal(
    read_pad$name_pft,
    c("rainfed grassland", "irrigated grassland")
  )
})

testthat::test_that("read_lpjml_npp rejects bad years/first_year/dir/var", {
  testthat::skip_if_not_installed("ncdf4")
  cube <- .lpjml_npp_fixture_cube()

  for (bad_y in list(
    NA,
    NaN,
    Inf,
    1901.5,
    1e12,
    "1901",
    c(1901L, NA_integer_)
  )) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::read_lpjml_npp("npp", run_dir = cube$dir, years = bad_y)
      )
    )
  }

  # Also reject bad years when data = is supplied (NA must not match NA year).
  d_na <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = NA_integer_,
    npft = 1L,
    name_pft = "a",
    value = 10
  )
  testthat::expect_error(whep::read_lpjml_npp(data = d_na, years = NA_integer_))

  for (bad_fy in list(
    NA,
    NaN,
    Inf,
    c(1901L, 1902L),
    integer(0L),
    1901.5,
    1e12,
    "1901"
  )) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::read_lpjml_npp("npp", run_dir = cube$dir, first_year = bad_fy)
      )
    )
  }

  for (bad_dir in list(c("a", "b"), character(0L), 123, NA_character_)) {
    testthat::expect_error(
      whep::read_lpjml_npp("npp", run_dir = bad_dir)
    )
  }

  # Directory named pft_npp.nc must abort cleanly.
  dir_sub <- withr::local_tempdir()
  dir.create(file.path(dir_sub, "pft_npp.nc"))
  testthat::expect_error(
    whep::read_lpjml_npp("npp", run_dir = dir_sub),
    "pft_npp\\.nc"
  )

  # Direct .lpjml_npp_read_cube rejects invalid var and missing time dim.
  testthat::expect_error(
    whep:::.lpjml_npp_read_cube("bad_var", cube$dir, 1901L, NULL),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.lpjml_npp_keep_years(list(dim = list()), 1901L, NULL),
    "time"
  )
})
