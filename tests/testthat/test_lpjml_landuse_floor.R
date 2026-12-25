# whep#985: the LPJmL landuse NetCDF is float32, and filtering its fractions
# on `value > 0` let arithmetic residue through -- down to 1.401e-45, the
# smallest float32 denormal. `.floor_landuse_fractions()` drops what float32
# cannot resolve at the cell's own scale and folds it back into the cell.

.flt_eps <- 2^-23
.flt_min <- 2^-126

# Round a double to float32 the way `ncvar_put(prec = "float")` stores it.
.as_float32 <- function(x) {
  readBin(writeBin(x, raw(), size = 4L), "double", n = length(x), size = 4L)
}

.lu_cells <- function() {
  tibble::tribble(
    ~year, ~pft, ~row, ~col, ~value,
    2000L,   1L,   1L,   1L,   0.4,
    2000L,   2L,   1L,   1L,   0.2,
    2000L,   3L,   1L,   1L,   1e-45,
    2000L,   4L,   1L,   1L,   1e-12,
    2000L,   5L,   1L,   1L,   0,
    2000L,   1L,   1L,   2L,   1e-30,
    2000L,   2L,   1L,   2L,   3e-31,
    2000L,   1L,   2L,   1L,   1e-40,
    2000L,   2L,   2L,   1L,   2e-40
  ) |>
    data.table::as.data.table()
}

.cell_sums <- function(lu) {
  lu[, .(total = sum(value)), by = .(year, row, col)][order(year, row, col)]
}

testthat::test_that("sub-resolution and denormal fractions are dropped", {
  out <- whep:::.floor_landuse_fractions(.lu_cells())

  # Cell (1, 1): 1e-45 is denormal and 1e-12 is below 0.6 * FLT_EPSILON; the
  # exact zero goes too. Cell (1, 2) is tiny but internally resolvable, so
  # both of its bands survive. Cell (2, 1) is denormal throughout and goes.
  kept <- out[order(row, col, pft), .(row, col, pft)]
  testthat::expect_equal(kept$row, c(1L, 1L, 1L, 1L))
  testthat::expect_equal(kept$col, c(1L, 1L, 2L, 2L))
  testthat::expect_equal(kept$pft, c(1L, 2L, 1L, 2L))
  testthat::expect_true(all(out$value >= .flt_min))
})

testthat::test_that("every surviving cell keeps its land-use total", {
  lu <- .lu_cells()
  out <- whep:::.floor_landuse_fractions(lu)
  before <- .cell_sums(lu)[.cell_sums(out), on = .(year, row, col)]

  # At most five bands per cell here: the rescale-and-sum rounding bound is
  # five DBL_EPSILON (see the random-grid test below for the derivation).
  testthat::expect_lt(
    max(abs(before$i.total / before$total - 1)),
    5 * .Machine$double.eps
  )
  # The fold-back is of the order of float32 resolution, not a real shift.
  testthat::expect_lt(
    abs(out[pft == 1L & col == 1L, value] / 0.4 - 1),
    .flt_eps
  )
})

testthat::test_that("the floor conserves mass on a heavy-tailed random grid", {
  withr::local_seed(985)
  n_cells <- 2000L
  n_bands <- 32L
  # Exact powers of two, 2^-5 .. 2^-157 (~5.5e-48): the log-uniform shape of
  # the allocation tail in #985, reaching past FLT_TRUE_MIN. Powers of two are
  # exact in every libm, so the input is bit-identical on every platform and
  # 32 bands of at most 2^-5 keep each cell total at or below 1.
  lu <- data.table::data.table(
    year = 2000L,
    row = rep(seq_len(n_cells), each = n_bands),
    col = 1L,
    pft = rep(seq_len(n_bands), times = n_cells),
    value = 2^-(5L + sample.int(153L, n_bands * n_cells, replace = TRUE) - 1L)
  )
  out <- whep:::.floor_landuse_fractions(lu)
  totals <- .cell_sums(lu)[.cell_sums(out), on = .(year, row, col)]

  # Tolerances are rounding bounds, not tuned. Per cell the rescale is one
  # correctly rounded product per band plus a sum of at most `n_bands` terms,
  # so its error is below `n_bands * DBL_EPSILON`. The global sum of `n` terms
  # carries the recursive-summation bound `n * DBL_EPSILON`, which also covers
  # platforms that accumulate `sum()` in plain double rather than long double
  # (arm64 macOS) -- the difference that failed CI at a fixed 1e-14.
  cell_tol <- n_bands * .Machine$double.eps
  global_tol <- nrow(lu) * .Machine$double.eps
  cell_err <- abs(totals$i.total / totals$total - 1)
  global_err <- abs(sum(out$value) / sum(lu$value) - 1)

  # The check can fail: the mass the floor drops is far above both bounds,
  # so a floor that dropped it without folding it back would be caught.
  dropped <- lu[!out, on = .(year, row, col, pft)]
  testthat::expect_gt(sum(dropped$value) / sum(lu$value), 1e3 * global_tol)
  testthat::expect_gt(
    max(dropped$value / .cell_sums(lu)$total[dropped$row]),
    1e3 * cell_tol
  )

  testthat::expect_lt(nrow(out), nrow(lu))
  testthat::expect_equal(nrow(totals), n_cells)
  testthat::expect_lt(max(cell_err), cell_tol)
  testthat::expect_lt(global_err, global_tol)
  # Both bounds sit far inside float32 resolution: no total moves by a bit
  # the float32 file could store.
  testthat::expect_lt(global_tol, .flt_eps * 1e-3)
  # Nothing survives that sits past the last significant bit of its cell.
  out[, cell_total := sum(value), by = row]
  testthat::expect_true(all(out$value >= out$cell_total * .flt_eps))
  # And after the float32 cast nothing is denormal.
  stored <- .as_float32(out$value)
  testthat::expect_false(any(stored > 0 & stored < .flt_min))
})

testthat::test_that("the float32 cast of a surviving cell keeps its total", {
  lu <- .lu_cells()
  out <- whep:::.floor_landuse_fractions(lu)
  stored <- .as_float32(out$value)
  # Against the double total the pre-floor file would have stored, the
  # difference is inside float32 rounding of the cell total.
  cell_11 <- out$row == 1L & out$col == 1L
  testthat::expect_lt(
    abs(sum(stored[cell_11]) - (0.6 + 1e-12 + 1e-45)),
    0.6 * .flt_eps
  )
})

testthat::test_that("method = 'denormal' drops only what float32 cannot hold", {
  out <- whep:::.floor_landuse_fractions(.lu_cells(), method = "denormal")

  # 1e-12 is sub-resolution for its cell but a normal float32, so it stays.
  testthat::expect_true(any(abs(out$value - 1e-12) < 1e-20))
  testthat::expect_true(any(out$value == 1e-30))
  testthat::expect_false(any(out$value < .flt_min))
  testthat::expect_equal(sum(out$row == 2L), 0L)
})

testthat::test_that("method = 'none' returns the input unchanged", {
  lu <- .lu_cells()
  testthat::expect_identical(
    whep:::.floor_landuse_fractions(lu, method = "none"),
    lu
  )
})

testthat::test_that("an empty input comes back empty", {
  empty <- .lu_cells()[0L]
  testthat::expect_equal(nrow(whep:::.floor_landuse_fractions(empty)), 0L)
})

testthat::test_that("bad input aborts with a classed condition", {
  testthat::expect_error(
    whep:::.floor_landuse_fractions(.lu_cells()[, !"value"]),
    class = "whep_landuse_floor_columns"
  )
  testthat::expect_error(
    whep:::.floor_landuse_fractions(.lu_cells()[1L, value := -1]),
    class = "whep_landuse_floor_values"
  )
  testthat::expect_error(
    whep:::.floor_landuse_fractions(.lu_cells()[1L, value := NA_real_]),
    class = "whep_landuse_floor_values"
  )
  testthat::expect_error(
    whep:::.floor_landuse_fractions(.lu_cells(), method = "acre"),
    class = "rlang_error"
  )
})

# The hectare floor (whep#985): a band holding less than `min_ha` of land is
# not a crop stand. The cell areas below are hectares per cell.
.lu_cells_ha <- function() {
  tibble::tribble(
    ~year, ~pft, ~row, ~col, ~value, ~cell_area_ha,
    2000L,   1L,   1L,   1L,   0.4,    250000,
    2000L,   2L,   1L,   1L,   0.2,    250000,
    2000L,   3L,   1L,   1L,   2e-6,   250000,
    2000L,   4L,   1L,   1L,   8e-6,   250000,
    2000L,   1L,   1L,   2L,   1e-6,   250000,
    2000L,   2L,   1L,   2L,   3e-6,   250000,
    2000L,   1L,   2L,   1L,   0.5,    1e6
  ) |>
    data.table::as.data.table()
}

testthat::test_that("method = 'hectare' drops bands below min_ha", {
  lu <- .lu_cells_ha()
  out <- whep:::.floor_landuse_fractions(lu, method = "hectare")

  # Cell (1, 1): pft 3 is 0.5 ha and goes; pft 4 is 2 ha and stays. Cell
  # (1, 2) holds 0.25 ha and 0.75 ha, both under 1 ha: only its largest band
  # survives, carrying the whole cell, so the cell is never emptied.
  kept <- out[order(row, col, pft), .(row, col, pft)]
  testthat::expect_equal(kept$row, c(1L, 1L, 1L, 1L, 2L))
  testthat::expect_equal(kept$col, c(1L, 1L, 1L, 2L, 1L))
  testthat::expect_equal(kept$pft, c(1L, 2L, 4L, 2L, 1L))
  testthat::expect_equal(out[row == 1L & col == 2L, value], 4e-6)

  # Every cell keeps its land-use total.
  totals <- .cell_sums(lu)[.cell_sums(out), on = .(year, row, col)]
  testthat::expect_equal(nrow(totals), 3L)
  testthat::expect_lt(
    max(abs(totals$i.total / totals$total - 1)),
    4 * .Machine$double.eps
  )
  # The floor is in hectares, so it moves with the cell area.
  testthat::expect_equal(
    nrow(whep:::.floor_landuse_fractions(lu, "hectare", min_ha = 3)),
    4L
  )
})

testthat::test_that("method = 'hectare' also applies the float32 floor", {
  lu <- .lu_cells()[, cell_area_ha := 1e300]
  out <- whep:::.floor_landuse_fractions(lu, method = "hectare")
  testthat::expect_equal(
    out[order(row, col, pft)],
    whep:::.floor_landuse_fractions(.lu_cells())[order(row, col, pft)][,
      cell_area_ha := 1e300
    ]
  )
})

testthat::test_that("method = 'hectare' refuses an absent cell area", {
  testthat::expect_error(
    whep:::.floor_landuse_fractions(.lu_cells(), method = "hectare"),
    class = "whep_landuse_floor_columns"
  )
  testthat::expect_error(
    whep:::.floor_landuse_fractions(
      .lu_cells_ha()[1L, cell_area_ha := NA_real_],
      method = "hectare"
    ),
    class = "whep_landuse_floor_values"
  )
  testthat::expect_error(
    whep:::.floor_landuse_fractions(
      .lu_cells_ha(),
      method = "hectare",
      min_ha = -1
    ),
    class = "whep_landuse_floor_values"
  )
})

# The write step itself: `.write_lu_nc_chunk()` lives at script scope in
# inst/scripts/prepare_spatialize_all.R, so this part sources the script and
# skips where the script is not in the build (whep#402).
.source_prepare_spatialize()

# `.pft_nc_write_chunk()` is swapped for a recorder, so the test sees exactly
# the band values the writer hands to `ncvar_put()` without needing ncdf4.
.captured_lu_chunk <- function(..., rice_rainfed = 1e-12) {
  script_env <- environment(.write_lu_nc_chunk)
  real_writer <- script_env$.pft_nc_write_chunk
  withr::defer(assign(".pft_nc_write_chunk", real_writer, envir = script_env))
  captured <- NULL
  assign(
    ".pft_nc_write_chunk",
    function(nc_info, data_dt, ...) captured <<- data_dt,
    envir = script_env
  )
  grid <- make_target_grid()
  row_area_ha <- cell_area_ha_by_lat(grid$lat)
  cft <- tibble::tribble(
    ~lon,    ~lat,  ~year, ~cft_name,           ~rainfed_ha, ~irrigated_ha,
    -179.75, 83.75, 2000L, "temperate_cereals", 0.3,         0,
    -179.75, 83.75, 2000L, "maize",             1e-45,       0,
    -179.75, 83.75, 2000L, "rice",              rice_rainfed, 0.1
  ) |>
    dplyr::mutate(dplyr::across(c(rainfed_ha, irrigated_ha), \(x) {
      x * row_area_ha[1L]
    }))
  .write_lu_nc_chunk(
    list(),
    cft,
    NULL,
    2000L,
    2000L,
    grid,
    row_area_ha,
    ...
  )
  captured
}

testthat::test_that("the landuse writer emits no denormal and keeps the cell", {
  .need_spatialize_helper(".write_lu_nc_chunk")
  # The default, so this also runs against a writer with no floor at all.
  written <- .captured_lu_chunk()
  stored <- .as_float32(written$value)

  testthat::expect_false(any(stored > 0 & stored < .flt_min))
  testthat::expect_false(any(stored < sum(stored) * .flt_eps))
  testthat::expect_setequal(written$pft, c(1L, 18L))
  testthat::expect_equal(sum(written$value), 0.4 + 1e-12 + 1e-45)
})

testthat::test_that("landuse_floor = 'none' reproduces the unfloored writer", {
  .need_spatialize_helper(".write_lu_nc_chunk")
  written <- .captured_lu_chunk(landuse_floor = "none")

  # The pre-#985 file: the 1e-45 band reaches the float32 cast as a denormal.
  stored <- .as_float32(written$value)
  testthat::expect_true(any(stored > 0 & stored < .flt_min))
})

testthat::test_that("landuse_floor = 'hectare' drops a sub-hectare band", {
  .need_spatialize_helper(".write_lu_nc_chunk")
  # Rainfed rice at 1e-7 of a ~33,800 ha polar cell is ~0.003 ha: float32
  # resolves it, so the default keeps it, but it is not a hectare.
  kept <- .captured_lu_chunk(rice_rainfed = 1e-7)
  written <- .captured_lu_chunk(
    landuse_floor = "hectare",
    rice_rainfed = 1e-7
  )
  testthat::expect_gt(nrow(kept), nrow(written))
  testthat::expect_setequal(written$pft, c(1L, 18L))
  testthat::expect_false("cell_area_ha" %in% names(written))
  testthat::expect_equal(sum(written$value), 0.4 + 1e-7 + 1e-45)
})

# ---- mechanical invariant & edge-case regressions ---------------------------

testthat::test_that("restricted provenance survives flooring on dt and tbl", {
  lu_dt <- whep::whep_carry_access(
    data.table::copy(.lu_cells_ha())[, data_access := "restricted"]
  )[, data_access := NULL]
  lu_tbl <- whep::whep_carry_access(
    tibble::as_tibble(.lu_cells_ha()) |>
      dplyr::mutate(data_access = "restricted")
  ) |>
    dplyr::select(-data_access)

  for (inp in list(lu_dt, lu_tbl)) {
    for (m in c("float32_resolution", "denormal", "hectare", "none")) {
      out <- whep:::.floor_landuse_fractions(inp, method = m)
      testthat::expect_s3_class(out, "whep_restricted_dt")
      testthat::expect_s3_class(out, "data.table")
      testthat::expect_identical(whep::whep_data_access(out), "restricted")
      agg <- dplyr::summarise(tibble::as_tibble(out), s = sum(value))
      testthat::expect_identical(whep::whep_data_access(agg), "restricted")
    }
    empty_out <- whep:::.floor_landuse_fractions(inp[0L, ])
    testthat::expect_s3_class(empty_out, "whep_restricted_dt")
    testthat::expect_identical(whep::whep_data_access(empty_out), "restricted")
  }

  # All-denormal input reduced to 0 rows still keeps restricted provenance.
  denorm_dt <- whep::whep_carry_access(
    data.table::data.table(
      year = 2000L,
      row = 1L,
      col = 1L,
      value = c(1e-40, 2e-40),
      data_access = "restricted"
    )
  )[, data_access := NULL]
  out_den <- whep:::.floor_landuse_fractions(denorm_dt)
  testthat::expect_identical(nrow(out_den), 0L)
  testthat::expect_s3_class(out_den, "whep_restricted_dt")
  testthat::expect_identical(whep::whep_data_access(out_den), "restricted")
})

testthat::test_that("caller columns named like internal scratch cols survive", {
  lu <- data.table::copy(.lu_cells())
  lu[, `:=`(
    cell_total_ = paste0("ct_", seq_len(.N)),
    keep_ = seq_len(.N) * 10L,
    kept_total_ = seq_len(.N) / 2
  )]
  orig_names <- names(lu)
  out <- whep:::.floor_landuse_fractions(lu)

  testthat::expect_identical(names(out), orig_names)
  testthat::expect_identical(out$cell_total_, c("ct_1", "ct_2", "ct_6", "ct_7"))
  testthat::expect_identical(out$keep_, c(10L, 20L, 60L, 70L))
  testthat::expect_identical(out$kept_total_, c(0.5, 1, 3, 3.5))

  # Even when a colliding column is itself in cell_cols.
  lu_key <- data.table::data.table(
    keep_ = c(1L, 1L),
    pft = c(1L, 2L),
    value = c(0.5, 1e-12)
  )
  out_key <- whep:::.floor_landuse_fractions(lu_key, cell_cols = "keep_")
  testthat::expect_identical(names(out_key), c("keep_", "pft", "value"))
  testthat::expect_identical(out_key$keep_, 1L)
  testthat::expect_equal(out_key$value, 0.5 + 1e-12)
})

testthat::test_that("non-df, non-numeric, and bad cell_cols inputs abort", {
  testthat::expect_error(
    whep:::.floor_landuse_fractions(NULL),
    class = "whep_landuse_floor_columns"
  )
  testthat::expect_error(
    whep:::.floor_landuse_fractions(list(year = 2000L, value = 0.5)),
    class = "whep_landuse_floor_columns"
  )

  # Logical and 0-row character value columns must not slip through.
  lu_lgl <- data.table::data.table(
    year = 2000L,
    row = 1L,
    col = 1L,
    value = c(TRUE, FALSE)
  )
  testthat::expect_error(
    whep:::.floor_landuse_fractions(lu_lgl),
    class = "whep_landuse_floor_values"
  )
  lu_chr0 <- data.table::data.table(
    year = integer(),
    row = integer(),
    col = integer(),
    value = character()
  )
  testthat::expect_error(
    whep:::.floor_landuse_fractions(lu_chr0),
    class = "whep_landuse_floor_values"
  )

  # Logical and 0-row character cell_area_ha under hectare method.
  lu_ha_lgl <- data.table::copy(.lu_cells())[, cell_area_ha := TRUE]
  testthat::expect_error(
    whep:::.floor_landuse_fractions(lu_ha_lgl, method = "hectare"),
    class = "whep_landuse_floor_values"
  )
  lu_ha_chr0 <- data.table::data.table(
    year = integer(),
    row = integer(),
    col = integer(),
    value = double(),
    cell_area_ha = character()
  )
  testthat::expect_error(
    whep:::.floor_landuse_fractions(lu_ha_chr0, method = "hectare"),
    class = "whep_landuse_floor_values"
  )

  # Inf / NaN / bad min_ha values.
  testthat::expect_error(
    whep:::.floor_landuse_fractions(.lu_cells()[1L, value := Inf]),
    class = "whep_landuse_floor_values"
  )
  testthat::expect_error(
    whep:::.floor_landuse_fractions(.lu_cells()[1L, value := NaN]),
    class = "whep_landuse_floor_values"
  )
  testthat::expect_error(
    whep:::.floor_landuse_fractions(
      .lu_cells_ha(),
      method = "hectare",
      min_ha = Inf
    ),
    class = "whep_landuse_floor_values"
  )
  testthat::expect_error(
    whep:::.floor_landuse_fractions(
      .lu_cells_ha(),
      method = "hectare",
      min_ha = c(1, 2)
    ),
    class = "whep_landuse_floor_values"
  )

  # Invalid cell_cols specifications.
  lu <- .lu_cells_ha()
  for (bad_cols in list(
    character(0),
    NULL,
    NA_character_,
    123,
    c("row", "row"),
    "value"
  )) {
    testthat::expect_error(
      whep:::.floor_landuse_fractions(lu, cell_cols = bad_cols),
      class = "whep_landuse_floor_columns"
    )
  }
  testthat::expect_error(
    whep:::.floor_landuse_fractions(
      lu,
      method = "hectare",
      cell_cols = c("year", "cell_area_ha")
    ),
    class = "whep_landuse_floor_columns"
  )
})

testthat::test_that("tibble inputs return data.table and inputs are unmutated", {
  tbl0 <- tibble::as_tibble(.lu_cells())[0L, ]
  testthat::expect_true(data.table::is.data.table(
    whep:::.floor_landuse_fractions(tbl0)
  ))
  tbl1 <- tibble::as_tibble(.lu_cells())
  testthat::expect_true(data.table::is.data.table(
    whep:::.floor_landuse_fractions(tbl1, method = "none")
  ))

  # Mutating the returned data.table from method = "none" must not alias lu.
  lu <- .lu_cells()
  orig_val <- lu$value[1L]
  out_none <- whep:::.floor_landuse_fractions(lu, method = "none")
  out_none[1L, value := 999]
  testthat::expect_identical(lu$value[1L], orig_val)

  # Integer value and cell_area_ha promote cleanly without overflow or warning.
  lu_int <- data.table::data.table(
    year = 2000L,
    pft = 1:3,
    row = 1L,
    col = 1L,
    value = c(2L, 2L, 1L),
    cell_area_ha = c(1000000000L, 1000000000L, 1000000000L)
  )
  out_int <- testthat::expect_no_warning(
    whep:::.floor_landuse_fractions(
      lu_int,
      method = "hectare",
      min_ha = 1.5e9
    )
  )
  testthat::expect_identical(typeof(out_int$value), "double")
  testthat::expect_equal(out_int$value, c(2.5, 2.5))
  testthat::expect_equal(sum(out_int$value), 5)
})
