# Write a tiny HYDE-style ESRI ASCII grid ZIP covering exactly
# `n_lon_blocks` x `n_lat_blocks` WHEP 0.5-degree cells (each block is 6x6
# fine cells, since 0.5 / 0.0833333 = 6), zipped the same way as the real
# "{year}AD_pop.zip" archive (containing "urbc_{year}AD.asc", and any other
# `members`), so the test exercises the real zip-read-parse path, not a
# shortcut. `members` maps each member prefix to its fill value.
.hyde_fixture_zip <- function(
  year = 1900L,
  n_lon_blocks = 1L,
  n_lat_blocks = 1L,
  fill_value = 100,
  nodata_cells = integer(0),
  members = c(urbc = fill_value),
  .local_envir = parent.frame()
) {
  testthat::skip_if_not_installed("zip")
  dir <- withr::local_tempdir(.local_envir = .local_envir)
  cellsize <- 0.0833333
  ncols <- 6L * n_lon_blocks
  nrows <- 6L * n_lat_blocks
  header <- c(
    paste("ncols", ncols),
    paste("nrows", nrows),
    "xllcorner -180.0",
    "yllcorner -90.0",
    paste("cellsize", cellsize),
    "NODATA_value -9999.0"
  )
  # Only the northwest-most block is needed: place the fine grid starting at
  # the grid origin so the resulting block center matches the real-grid
  # formula (lon_block[1] = -180 + 0.25, lat_block[1] = 90 - 0.25).
  asc_names <- vapply(
    names(members),
    function(prefix) {
      values <- rep(members[[prefix]], ncols * nrows)
      values[nodata_cells] <- -9999
      mat <- matrix(values, nrow = nrows, ncol = ncols, byrow = TRUE)
      rows <- apply(mat, 1, paste, collapse = " ")
      asc_name <- paste0(prefix, "_", year, "AD.asc")
      writeLines(c(header, rows), file.path(dir, asc_name))
      asc_name
    },
    character(1)
  )

  zip_path <- file.path(dir, paste0(year, "AD_pop.zip"))
  withr::with_dir(dir, zip::zip(basename(zip_path), unname(asc_names)))

  list(
    dir = dir,
    n_cells = n_lon_blocks * n_lat_blocks,
    fine_cells_per_block = 36L,
    fill_value = fill_value
  )
}

testthat::test_that("read_hyde_population sums fine cells into one 0.5-deg cell", {
  testthat::skip_if_not_installed("pointblank")
  fixture <- .hyde_fixture_zip(
    year = 1900L,
    n_lon_blocks = 1L,
    n_lat_blocks = 1L
  )
  result <- whep::read_hyde_population(
    hyde_dir = fixture$dir,
    years = 1900L,
    variable = "urban"
  )

  pointblank::expect_col_exists(result, c("lon", "lat", "year", "urban_pop"))
  testthat::expect_equal(nrow(result), 1L)
  testthat::expect_equal(
    result$urban_pop,
    fixture$fine_cells_per_block * fixture$fill_value
  )
})

testthat::test_that("read_hyde_population maps block centers correctly", {
  fixture <- .hyde_fixture_zip(
    year = 1900L,
    n_lon_blocks = 1L,
    n_lat_blocks = 1L
  )
  result <- whep::read_hyde_population(
    hyde_dir = fixture$dir,
    years = 1900L,
    variable = "urban"
  )

  # xllcorner = -180 fixes the WEST edge of the grid (column 1), so the
  # single fine block's 0.5-degree block center has lon = -180 + 0.25. Row 1
  # of the data matrix is the NORTHERNMOST row (standard ESRI convention:
  # data starts at yllcorner + cellsize*nrows and decreases), so the single
  # fine block sits at the NORTH edge, giving lat = 90 - 0.25.
  testthat::expect_equal(result$lon, -179.75)
  testthat::expect_equal(result$lat, 89.75)
})

testthat::test_that("read_hyde_population keeps adjacent 0.5-deg cells separate", {
  fixture <- .hyde_fixture_zip(
    year = 1900L,
    n_lon_blocks = 2L,
    n_lat_blocks = 1L
  )
  result <- whep::read_hyde_population(
    hyde_dir = fixture$dir,
    years = 1900L,
    variable = "urban"
  )

  testthat::expect_equal(nrow(result), 2L)
  testthat::expect_setequal(result$lon, c(-179.75, -179.25))
  testthat::expect_true(all(
    result$urban_pop == fixture$fine_cells_per_block * fixture$fill_value
  ))
})

testthat::test_that("read_hyde_population drops NODATA cells", {
  fixture <- .hyde_fixture_zip(
    year = 1900L,
    n_lon_blocks = 1L,
    n_lat_blocks = 1L,
    nodata_cells = c(1L, 2L, 3L)
  )
  result <- whep::read_hyde_population(
    hyde_dir = fixture$dir,
    years = 1900L,
    variable = "urban"
  )

  testthat::expect_equal(
    result$urban_pop,
    (fixture$fine_cells_per_block - 3L) * fixture$fill_value
  )
})

testthat::test_that("all-NODATA blocks are absent rather than false zeros", {
  fixture <- .hyde_fixture_zip(
    year = 1900L,
    n_lon_blocks = 1L,
    n_lat_blocks = 1L,
    nodata_cells = seq_len(36L)
  )
  result <- whep::read_hyde_population(
    hyde_dir = fixture$dir,
    years = 1900L,
    variable = "urban"
  )

  testthat::expect_equal(nrow(result), 0L)
  testthat::expect_identical(
    names(result),
    c("lon", "lat", "year", "urban_pop")
  )
})

testthat::test_that("read_hyde_population reads multiple years", {
  fixture_1900 <- .hyde_fixture_zip(year = 1900L, fill_value = 100)
  fixture_1950 <- .hyde_fixture_zip(year = 1950L, fill_value = 200)
  file.copy(
    file.path(fixture_1950$dir, "1950AD_pop.zip"),
    file.path(fixture_1900$dir, "1950AD_pop.zip")
  )
  result <- whep::read_hyde_population(
    hyde_dir = fixture_1900$dir,
    years = c(1900L, 1950L),
    variable = "urban"
  )

  testthat::expect_setequal(result$year, c(1900L, 1950L))
  testthat::expect_equal(
    result$urban_pop[result$year == 1900L],
    36L * 100
  )
  testthat::expect_equal(
    result$urban_pop[result$year == 1950L],
    36L * 200
  )
})

testthat::test_that("read_hyde_population requires years to be specified", {
  testthat::expect_error(
    whep::read_hyde_population(hyde_dir = "some/dir"),
    "years"
  )
})

testthat::test_that("read_hyde_population aborts on BC years", {
  testthat::expect_error(
    whep::read_hyde_population(hyde_dir = "some/dir", years = -100L),
    "AD"
  )
})

testthat::test_that("read_hyde_population example fixture is schema-complete", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::read_hyde_population(example = TRUE)
  pointblank::expect_col_exists(out, c("lon", "lat", "year", "total_pop"))
  pointblank::expect_col_vals_gte(out, "total_pop", 0)
  urban <- whep::read_hyde_population(variable = "urban", example = TRUE)
  testthat::expect_identical(names(urban), c("lon", "lat", "year", "urban_pop"))
})

testthat::test_that("a HYDE variable missing from the archive is refused by name", {
  # The fixture archive holds only urbc; asking it for popc must name the
  # member rather than fail inside unz() or read another variable.
  fixture <- .hyde_fixture_zip(year = 1900L)
  testthat::expect_error(
    whep:::.read_hyde_year(1900L, fixture$dir, variable = "popc"),
    "popc_1900AD.asc"
  )
})

# ---- variable: total (default), urban, rural (issue 1304) --------------------

.hyde_three_counts <- function(nodata_cells = integer(0)) {
  .hyde_fixture_zip(
    year = 1900L,
    n_lon_blocks = 2L,
    n_lat_blocks = 1L,
    nodata_cells = nodata_cells,
    members = c(popc = 100, urbc = 30, rurc = 70),
    .local_envir = parent.frame()
  )
}

testthat::test_that("read_hyde_population reads the total population by default", {
  fixture <- .hyde_three_counts()
  result <- whep::read_hyde_population(hyde_dir = fixture$dir, years = 1900L)
  testthat::expect_identical(
    names(result),
    c("lon", "lat", "year", "total_pop")
  )
  testthat::expect_equal(result$total_pop, rep(36 * 100, 2))
})

testthat::test_that("each variable reads its own HYDE member", {
  fixture <- .hyde_three_counts()
  read <- function(variable) {
    whep::read_hyde_population(
      hyde_dir = fixture$dir,
      years = 1900L,
      variable = variable
    )
  }
  testthat::expect_equal(read("urban")$urban_pop, rep(36 * 30, 2))
  testthat::expect_equal(read("rural")$rural_pop, rep(36 * 70, 2))
  testthat::expect_error(read("popc"), class = "rlang_error")
})

testthat::test_that("total equals urban plus rural in every 0.5-degree block", {
  # NODATA cells are dropped from every member alike, so the identity holds
  # per block even where a block is only partly populated.
  fixture <- .hyde_three_counts(nodata_cells = c(1L, 2L, 40L))
  read <- function(variable) {
    whep::read_hyde_population(
      hyde_dir = fixture$dir,
      years = 1900L,
      variable = variable
    )
  }
  joined <- read("total") |>
    dplyr::inner_join(read("urban"), by = c("lon", "lat", "year")) |>
    dplyr::inner_join(read("rural"), by = c("lon", "lat", "year"))
  testthat::expect_equal(nrow(joined), 2L)
  testthat::expect_equal(
    joined$total_pop,
    joined$urban_pop + joined$rural_pop
  )
})

testthat::test_that("the urban read reproduces the reader's former output", {
  # Before `variable` existed the reader always read urbc into `urban_pop`.
  # The same parse, block sum and column, byte for byte, under "urban".
  fixture <- .hyde_three_counts(nodata_cells = 5L)
  dir <- fixture$dir
  former <- whep:::.read_hyde_year(1900L, dir, variable = "urbc") |>
    tibble::as_tibble() |>
    dplyr::rename(urban_pop = "pop")
  testthat::expect_identical(
    whep::read_hyde_population(
      hyde_dir = dir,
      years = 1900L,
      variable = "urban"
    ),
    former
  )
})

testthat::test_that("aggregate = FALSE returns the native 5-arcmin cells", {
  fixture <- .hyde_three_counts(nodata_cells = 1L)
  native <- whep::read_hyde_population(
    hyde_dir = fixture$dir,
    years = 1900L,
    aggregate = FALSE
  )
  # 72 fine cells in two blocks, one of them NODATA and so absent.
  testthat::expect_equal(nrow(native), 71L)
  testthat::expect_true(all(native$total_pop == 100))
  # Their own centres, not the block centre: the first row is the
  # northwest-most fine cell after the dropped one.
  cellsize <- 0.0833333
  testthat::expect_equal(native$lon[1], -180 + cellsize * 1.5)
  testthat::expect_equal(native$lat[1], 90 - cellsize * 0.5)
  # And they sum back to the aggregated blocks.
  blocks <- whep::read_hyde_population(hyde_dir = fixture$dir, years = 1900L)
  testthat::expect_equal(sum(native$total_pop), sum(blocks$total_pop))
})

# ---- Mechanical invariants & edge-case guards ------------------------------

.hyde_write_custom_zip <- function(
  year,
  asc_name,
  lines,
  .local_envir = parent.frame()
) {
  testthat::skip_if_not_installed("zip")
  dir <- withr::local_tempdir(.local_envir = .local_envir)
  writeLines(lines, file.path(dir, asc_name))
  zip_path <- file.path(dir, paste0(year, "AD_pop.zip"))
  withr::with_dir(dir, zip::zip(basename(zip_path), asc_name))
  dir
}

testthat::test_that("read_hyde_population strips .internal.selfref and carries restricted access", {
  fixture <- .hyde_three_counts()
  res <- whep::read_hyde_population(hyde_dir = fixture$dir, years = 1900L)
  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_false(data.table::is.data.table(res))
  testthat::expect_null(attr(res, ".internal.selfref", exact = TRUE))

  yr_raw <- whep:::.read_hyde_year(1900L, fixture$dir, variable = "popc")
  testthat::expect_null(attr(yr_raw, ".internal.selfref", exact = TRUE))

  restricted_dir <- fixture$dir
  attr(restricted_dir, "data_access") <- "restricted"
  res_r <- whep::read_hyde_population(hyde_dir = restricted_dir, years = 1900L)
  testthat::expect_identical(whep::whep_data_access(res_r), "restricted")
})

testthat::test_that("read_hyde_population validates years, deduplicates, and emits integer years", {
  fixture <- .hyde_three_counts()

  testthat::expect_error(
    whep::read_hyde_population(hyde_dir = fixture$dir, years = integer(0)),
    class = "whep_hyde_invalid_years"
  )
  testthat::expect_error(
    whep::read_hyde_population(
      hyde_dir = fixture$dir,
      years = c(1900L, NA_integer_)
    ),
    class = "whep_hyde_invalid_years"
  )
  testthat::expect_error(
    whep::read_hyde_population(hyde_dir = fixture$dir, years = NaN),
    class = "whep_hyde_invalid_years"
  )
  testthat::expect_error(
    whep::read_hyde_population(hyde_dir = fixture$dir, years = Inf),
    class = "whep_hyde_invalid_years"
  )
  testthat::expect_error(
    whep::read_hyde_population(hyde_dir = fixture$dir, years = 1900.5),
    class = "whep_hyde_invalid_years"
  )
  testthat::expect_error(
    whep::read_hyde_population(hyde_dir = fixture$dir, years = 1e12),
    class = "whep_hyde_invalid_years"
  )

  dup <- whep::read_hyde_population(
    hyde_dir = fixture$dir,
    years = c(1900, 1900)
  )
  single <- whep::read_hyde_population(hyde_dir = fixture$dir, years = 1900L)
  testthat::expect_identical(dup, single)
  testthat::expect_type(dup$year, "integer")
})

testthat::test_that("read_hyde_population and .read_hyde_year validate bool flags and dir paths", {
  fixture <- .hyde_three_counts()

  testthat::expect_error(
    whep::read_hyde_population(
      hyde_dir = fixture$dir,
      years = 1900L,
      aggregate = NA
    ),
    class = "whep_hyde_invalid_flag"
  )
  testthat::expect_error(
    whep::read_hyde_population(
      hyde_dir = fixture$dir,
      years = 1900L,
      aggregate = "no"
    ),
    class = "whep_hyde_invalid_flag"
  )
  testthat::expect_error(
    whep::read_hyde_population(example = NA),
    class = "whep_hyde_invalid_flag"
  )
  testthat::expect_error(
    whep:::.read_hyde_year(1900L, fixture$dir, "popc", aggregate = NA),
    class = "whep_hyde_invalid_flag"
  )
  testthat::expect_error(
    whep::read_hyde_population(hyde_dir = c("a", "b"), years = 1900L),
    class = "whep_hyde_invalid_dir"
  )
  testthat::expect_error(
    whep::read_hyde_population(hyde_dir = character(0), years = 1900L),
    class = "whep_hyde_invalid_dir"
  )
  testthat::expect_error(
    whep::read_hyde_population(hyde_dir = NA_character_, years = 1900L),
    class = "whep_hyde_invalid_dir"
  )

  # A directory masquerading as the archive path must be rejected cleanly.
  fake_dir <- withr::local_tempdir()
  dir.create(file.path(fake_dir, "1900AD_pop.zip"))
  testthat::expect_error(
    whep::read_hyde_population(hyde_dir = fake_dir, years = 1900L),
    "archive not found"
  )
})

testthat::test_that("HYDE ASC parser normalizes headers and rejects corrupt grids", {
  # Leading spaces and case-insensitive header keys parse cleanly.
  row_str <- paste(rep("10", 6L), collapse = " ")
  dir_ws <- .hyde_write_custom_zip(
    1900L,
    "popc_1900AD.asc",
    c(
      "  NCOLS 6",
      "  NROWS 6",
      "  XLLCORNER -180.0",
      "  YLLCORNER -90.0",
      "  CELLSIZE 0.0833333",
      "  nodata_value -9999.0",
      rep(row_str, 6L)
    )
  )
  out_ws <- whep::read_hyde_population(hyde_dir = dir_ws, years = 1900L)
  testthat::expect_equal(out_ws$total_pop, 360)

  # Truncated header aborts cleanly.
  testthat::expect_error(
    whep:::.parse_asc_header(c("ncols 6", "nrows 6")),
    class = "whep_hyde_invalid_header"
  )

  # Dimension mismatch between header and matrix aborts instead of recycling.
  dir_dim <- .hyde_write_custom_zip(
    1900L,
    "popc_1900AD.asc",
    c(
      "ncols 6",
      "nrows 6",
      "xllcorner -180.0",
      "yllcorner -90.0",
      "cellsize 0.0833333",
      "NODATA_value -9999.0",
      rep(row_str, 3L)
    )
  )
  testthat::expect_error(
    whep::read_hyde_population(hyde_dir = dir_dim, years = 1900L),
    class = "whep_hyde_dim_mismatch"
  )

  # Non-finite cell values abort instead of poisoning sums.
  dir_inf <- .hyde_write_custom_zip(
    1900L,
    "popc_1900AD.asc",
    c(
      "ncols 6",
      "nrows 6",
      "xllcorner -180.0",
      "yllcorner -90.0",
      "cellsize 0.0833333",
      "NODATA_value -9999.0",
      "Inf 10 10 10 10 10",
      rep(row_str, 5L)
    )
  )
  testthat::expect_error(
    whep::read_hyde_population(hyde_dir = dir_inf, years = 1900L),
    class = "whep_hyde_nonfinite_grid"
  )

  # Negative non-NODATA population counts abort cleanly.
  dir_neg <- .hyde_write_custom_zip(
    1900L,
    "popc_1900AD.asc",
    c(
      "ncols 6",
      "nrows 6",
      "xllcorner -180.0",
      "yllcorner -90.0",
      "cellsize 0.0833333",
      "NODATA_value -9999.0",
      "-5 10 10 10 10 10",
      rep(row_str, 5L)
    )
  )
  testthat::expect_error(
    whep::read_hyde_population(hyde_dir = dir_neg, years = 1900L),
    class = "whep_hyde_negative_pop"
  )
})
