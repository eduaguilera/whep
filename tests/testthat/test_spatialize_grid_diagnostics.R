testthat::test_that("cell-basis shift conserves mass and measures border moves", {
  area_tbl <- tibble::tribble(
    ~lon,  ~lat,  ~cropland_ha,
    0.25,  50.25, 1000,
    0.75,  50.25,  500,
    1.25,  50.25,  600,
    1.75,  50.25,  800
  )
  centroid_grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,
    0.25,  50.25, "AAA-1900-2025",
    0.75,  50.25, "AAA-1900-2025",
    1.25,  50.25, "BBB-1900-2025",
    1.75,  50.25, "CCC-1900-2025"
  )
  # Cell (0.75, 50.25): 2-polity border split (AAA 0.6, BBB 0.4) -> 200 ha AAA->BBB.
  # Cell (1.25, 50.25): 3-polity tripoint (AAA 0.25, BBB 0.5, CCC 0.25) -> 300 ha
  # moves out of BBB (150 to AAA, 150 to CCC).
  fraction_grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    0.25,  50.25, "AAA-1900-2025", 1.00,
    0.75,  50.25, "AAA-1900-2025", 0.60,
    0.75,  50.25, "BBB-1900-2025", 0.40,
    1.25,  50.25, "AAA-1900-2025", 0.25,
    1.25,  50.25, "BBB-1900-2025", 0.50,
    1.25,  50.25, "CCC-1900-2025", 0.25,
    1.75,  50.25, "CCC-1900-2025", 1.00
  )

  diag <- whep::diagnose_grid_polity_shift(
    area_tbl,
    centroid_grid,
    fraction_grid
  )
  s <- attr(diag, "summary")

  testthat::expect_s3_class(diag, "tbl_df")
  testthat::expect_identical(s$basis, "cell")
  testthat::expect_identical(s$geo_col, "polity_code")
  testthat::expect_identical(s$area_col, "cropland_ha")

  # AAA: cent 1500, frac 1000 + 300 + 150 = 1450 (delta -50, cell_abs = 200 + 150 = 350)
  # BBB: cent  600, frac  200 + 300 =  500 (delta -100, cell_abs = 200 + 300 = 500)
  # CCC: cent  800, frac  150 + 800 =  950 (delta +150, cell_abs = 150)
  testthat::expect_identical(
    diag$polity_code,
    c("AAA-1900-2025", "BBB-1900-2025", "CCC-1900-2025")
  )
  testthat::expect_equal(diag$area_centroid, c(1500, 600, 800))
  testthat::expect_equal(diag$area_fraction, c(1450, 500, 950))
  testthat::expect_equal(diag$area_delta, c(-50, -100, 150))
  testthat::expect_equal(
    diag$area_rel_delta,
    c(-50 / 1500, -100 / 600, 150 / 800)
  )
  testthat::expect_equal(diag$border_area_centroid, c(500, 600, 0))
  testthat::expect_equal(diag$border_area_fraction, c(450, 500, 150))
  testthat::expect_equal(diag$border_area_delta, c(-50, -100, 150))
  testthat::expect_equal(diag$cell_abs_shift, c(350, 500, 150))
  testthat::expect_identical(diag$n_cells_centroid, c(2L, 1L, 1L))
  testthat::expect_identical(diag$n_cells_fraction, c(3L, 2L, 2L))
  testthat::expect_equal(diag$equiv_cells_fraction, c(1.85, 0.90, 1.25))
  testthat::expect_identical(diag$n_split_cells, c(2L, 2L, 1L))
  testthat::expect_true(all(diag$coverage_status == "both"))

  # Mass conservation and border shift invariants
  testthat::expect_equal(sum(diag$area_delta), 0)
  testthat::expect_equal(s$total_area_input, 2900)
  testthat::expect_equal(s$total_area_centroid, 2900)
  testthat::expect_equal(s$total_area_fraction, 2900)
  testthat::expect_equal(s$net_global_diff, 0)
  testthat::expect_equal(s$shared_cell_mass_diff, 0)
  testthat::expect_equal(s$cell_total_shifted_area, 0)
  testthat::expect_true(s$mass_conserved)
  testthat::expect_true(s$shared_cell_mass_conserved)
  testthat::expect_identical(s$n_split_border_cells, 2L)
  testthat::expect_identical(s$max_polities_per_cell, 3L)
  testthat::expect_equal(s$split_border_cell_share, 0.5)
  # Gross inter-polity shift: 200 ha (cell 2) + 300 ha (cell 3) = 500 ha.
  # Net polity-level shift after opposing border moves cancel: 150 ha.
  testthat::expect_equal(s$total_shifted_area, 500)
  testthat::expect_equal(s$net_polity_shifted_area, 150)
  testthat::expect_equal(s$shifted_area_share, 500 / 2900)

  testthat::skip_if_not_installed("pointblank")
  diag |>
    pointblank::expect_col_exists(c(
      "polity_code",
      "coverage_status",
      "n_cells_centroid",
      "n_cells_fraction",
      "equiv_cells_fraction",
      "n_split_cells",
      "area_centroid",
      "area_fraction",
      "area_delta",
      "border_area_centroid",
      "border_area_fraction",
      "cell_abs_shift"
    )) |>
    pointblank::expect_col_vals_in_set(
      "coverage_status",
      c("both", "gained", "lost", "zero_both")
    )
})

testthat::test_that("polity-basis diagnoses coverage gains, losses, zero-cell areas, and weights", {
  # area_code 10 & 20 covered in both; 30 gained in fraction; 40 lost in fraction;
  # 50 has zero cells in either grid (#695).
  area_tbl <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2010L, 10L,        15L,              600,
    2010L, 10L,        56L,              400,
    2010L, 20L,        15L,              800,
    2010L, 30L,        15L,              250,
    2010L, 40L,        15L,              120,
    2010L, 50L,        15L,               30
  )
  centroid_grid <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~cell_area_frac,
    0.25,  50.25, 10L,        1,
    0.75,  50.25, 10L,        1,
    1.25,  50.25, 20L,        1,
    1.75,  50.25, 40L,        1
  )
  fraction_grid <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~cell_area_frac,
    0.25,  50.25, 10L,        1.0,
    0.75,  50.25, 10L,        0.5,
    0.75,  50.25, 20L,        0.5,
    1.25,  50.25, 20L,        0.75,
    1.25,  50.25, 30L,        0.25
  )

  diag <- whep::diagnose_grid_polity_shift(
    area_tbl,
    centroid_grid,
    fraction_grid
  )
  s <- attr(diag, "summary")

  testthat::expect_identical(s$basis, "polity")
  testthat::expect_identical(s$geo_col, "area_code")
  testthat::expect_identical(diag$area_code, c(10L, 20L, 30L, 40L, 50L))
  testthat::expect_identical(
    diag$coverage_status,
    c("both", "both", "gained", "lost", "zero_both")
  )
  testthat::expect_identical(s$gained_polities, 30L)
  testthat::expect_identical(s$lost_polities, 40L)
  testthat::expect_identical(s$zero_both_polities, 50L)
  testthat::expect_identical(s$n_polities_both, 2L)
  testthat::expect_identical(s$n_polities_gained, 1L)
  testthat::expect_identical(s$n_polities_lost, 1L)
  testthat::expect_identical(s$n_polities_zero_both, 1L)

  # National mass accounting
  testthat::expect_equal(diag$reported_area, c(1000, 800, 250, 120, 30))
  testthat::expect_equal(diag$area_centroid, c(1000, 800, 0, 120, 0))
  testthat::expect_equal(diag$area_fraction, c(1000, 800, 250, 0, 0))
  testthat::expect_equal(diag$area_delta, c(0, 0, 250, -120, 0))
  testthat::expect_equal(s$total_area_input, 2200)
  testthat::expect_equal(s$total_area_centroid, 1920)
  testthat::expect_equal(s$unallocated_area_centroid, 280)
  testthat::expect_equal(s$total_area_fraction, 2050)
  testthat::expect_equal(s$unallocated_area_fraction, 150)
  testthat::expect_true(s$mass_conserved)
  testthat::expect_true(s$shared_cell_mass_conserved)

  # Area 10 (1000 ha): cent splits 500 / 500 across cells 1 & 2; frac weights
  # 1.0 / 0.5 -> 666.67 / 333.33 -> 166.67 ha moves from border to interior.
  # Area 20 (800 ha): cent puts 800 in cell 3; frac weights 0.5 / 0.75 ->
  # 320 in cell 2 and 480 in cell 3 -> 320 ha moves into border cell 2.
  testthat::expect_equal(diag$border_area_centroid[1:2], c(500, 800))
  testthat::expect_equal(diag$border_area_fraction[1:2], c(1000 / 3, 800))
  testthat::expect_equal(s$total_shifted_area, (1000 / 6) + 320)
  testthat::expect_gt(s$cell_total_shifted_area, 0)

  # Weighted allocation shifts border distribution relative to uniform weights
  cell_w <- tibble::tribble(
    ~lon,  ~lat,  ~cropland_ha,
    0.25,  50.25, 100,
    0.75,  50.25, 900,
    1.25,  50.25, 400,
    1.75,  50.25, 100
  )
  diag_w <- whep::diagnose_grid_polity_shift(
    area_tbl,
    centroid_grid,
    fraction_grid,
    cell_weights = cell_w
  )
  # For area 10 under centroid with weights 100 & 900: 900 ha in border cell 2.
  # Under fraction: 100*1 = 100 vs 900*0.5 = 450 -> 450/550 * 1000 = 818.18 ha.
  testthat::expect_equal(diag_w$border_area_centroid[1L], 900)
  testthat::expect_equal(diag_w$border_area_fraction[1L], 1000 * 450 / 550)
  testthat::expect_true(attr(diag_w, "summary")$mass_conserved)
})

testthat::test_that("cell-basis flags dropped/added cells, reassignments, and reporting_polities", {
  area_tbl <- tibble::tribble(
    ~lon,  ~lat,  ~pasture_ha,
    0.25,  50.25, 300,
    0.75,  50.25, 250,
    1.25,  50.25, 150
  )
  centroid_grid <- tibble::tribble(
    ~lon,  ~lat,  ~area_code,
    0.25,  50.25, 10L,
    0.75,  50.25, 20L
  )
  # Cell (0.25, 50.25) reassigned from 10 -> 11 (single-polity reassignment).
  # Cell (0.75, 50.25) dropped from fraction_grid (centroid-only, 250 ha).
  # Cell (1.25, 50.25) added in fraction_grid (fraction-only, 150 ha).
  fraction_grid <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~area_frac,
    0.25,  50.25, 11L,        1.0,
    1.25,  50.25, 30L,        1.0
  )

  diag <- whep::diagnose_grid_polity_shift(
    area_tbl,
    centroid_grid,
    fraction_grid,
    reporting_polities = c(10L, 99L)
  )
  s <- attr(diag, "summary")

  testthat::expect_identical(diag$area_code, c(10L, 11L, 20L, 30L, 99L))
  testthat::expect_identical(
    diag$coverage_status,
    c("lost", "gained", "lost", "gained", "zero_both")
  )
  testthat::expect_identical(s$n_cells_shared, 1L)
  testthat::expect_identical(s$n_cells_centroid_only, 1L)
  testthat::expect_identical(s$n_cells_fraction_only, 1L)
  testthat::expect_identical(s$n_reassigned_single_cells, 1L)
  testthat::expect_equal(s$dropped_grid_cell_area, 250)
  testthat::expect_equal(s$added_grid_cell_area, 150)
  testthat::expect_equal(s$total_shifted_area, 300)
  testthat::expect_equal(s$shared_cell_mass_diff, 0)
  testthat::expect_equal(s$net_global_diff, -100)
  testthat::expect_true(s$shared_cell_mass_conserved)
  testthat::expect_false(s$mass_conserved)
})

testthat::test_that("non-unit fraction shares fail mass-conservation check", {
  area_tbl <- tibble::tribble(
    ~lon,  ~lat,  ~cropland_ha,
    0.25,  50.25, 1000
  )
  centroid_grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,
    0.25,  50.25, "AAA-1900-2025"
  )
  bad_frac <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    0.25,  50.25, "AAA-1900-2025", 0.5,
    0.25,  50.25, "BBB-1900-2025", 0.3
  )

  diag <- whep::diagnose_grid_polity_shift(area_tbl, centroid_grid, bad_frac)
  s <- attr(diag, "summary")

  testthat::expect_equal(s$max_share_sum_residual, 0.2)
  testthat::expect_equal(s$shared_cell_mass_diff, -200)
  testthat::expect_false(s$shared_cell_mass_conserved)
  testthat::expect_false(s$mass_conserved)
})

testthat::test_that("empty area_tbl and alternative share columns work cleanly", {
  empty_cell <- tibble::tibble(
    lon = numeric(0L),
    lat = numeric(0L),
    cropland_ha = numeric(0L)
  )
  empty_pol <- tibble::tibble(
    polity_code = character(0L),
    harvested_area_ha = numeric(0L)
  )
  cent <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,
    0.25,  50.25, "AAA-1900-2025"
  )
  frac <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~country_frac,
    0.25,  50.25, "AAA-1900-2025", 1.0
  )

  d_cell <- whep::diagnose_grid_polity_shift(empty_cell, cent, frac)
  d_pol <- whep::diagnose_grid_polity_shift(empty_pol, cent, frac)

  testthat::expect_equal(attr(d_cell, "summary")$total_shifted_area, 0)
  testthat::expect_true(attr(d_cell, "summary")$mass_conserved)
  testthat::expect_equal(attr(d_pol, "summary")$total_shifted_area, 0)
  testthat::expect_true(attr(d_pol, "summary")$mass_conserved)
})

testthat::test_that("diagnose_grid_polity_shift validates inputs with typed errors", {
  area_cell <- tibble::tribble(
    ~lon,  ~lat,  ~cropland_ha,
    0.25,  50.25, 100
  )
  cent <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,
    0.25,  50.25, "AAA-1900-2025"
  )
  frac <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    0.25,  50.25, "AAA-1900-2025", 1.0
  )

  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_cell, cent, frac, basis = "bogus")
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_cell, cent, frac, tol = -1),
    class = "whep_grid_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift("bad", cent, frac),
    class = "whep_grid_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(
      area_cell,
      tibble::tibble(lon = 0.25, lat = 50.25, area_code = 1L),
      frac
    ),
    class = "whep_grid_diag_key_mismatch"
  )

  both_keys <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AAA-1900-2025",
    cropland_ha = 100
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(both_keys, cent, frac),
    class = "whep_grid_diag_basis"
  )

  ambig_area <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    cropland_ha = 100,
    pasture_ha = 50
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(ambig_area, cent, frac),
    class = "whep_grid_diag_area_col"
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(
      area_cell,
      cent,
      frac,
      area_col = "missing_col"
    ),
    class = "whep_grid_diag_area_col"
  )

  multi_yr <- tibble::tribble(
    ~year, ~lon,  ~lat,  ~cropland_ha,
    2010L, 0.25,  50.25, 100,
    2011L, 0.25,  50.25, 120
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(multi_yr, cent, frac),
    class = "whep_grid_diag_multi_year"
  )

  testthat::expect_error(
    whep::diagnose_grid_polity_shift(
      area_cell,
      cent,
      frac,
      cell_weights = area_cell
    ),
    class = "whep_grid_diag_unused_weights"
  )

  neg_area <- tibble::tibble(lon = 0.25, lat = 50.25, cropland_ha = -5)
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(neg_area, cent, frac),
    class = "whep_grid_diag_invalid_area"
  )

  dup_cent <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,
    0.25,  50.25, "AAA-1900-2025",
    0.25,  50.25, "BBB-1900-2025"
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_cell, dup_cent, frac),
    class = "whep_grid_diag_centroid_dup"
  )

  bad_cent_share <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AAA-1900-2025",
    cell_area_frac = 0.5
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_cell, bad_cent_share, frac),
    class = "whep_grid_diag_invalid_share"
  )

  landfrac_only <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AAA-1900-2025",
    landfrac = 0.8
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_cell, cent, landfrac_only),
    class = "whep_grid_diag_missing_share"
  )

  bad_frac_val <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AAA-1900-2025",
    polity_frac = 1.5
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_cell, cent, bad_frac_val),
    class = "whep_grid_diag_invalid_share"
  )

  dup_frac <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    0.25,  50.25, "AAA-1900-2025", 0.5,
    0.25,  50.25, "AAA-1900-2025", 0.5
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_cell, cent, dup_frac),
    class = "whep_grid_diag_fraction_dup"
  )
})

testthat::test_that("prepare_spatialize_all defaults to centroid and wires opt-in polity_fraction", {
  path <- .prepare_spatialize_path()
  if (!nzchar(path)) {
    .skip_no_prepare_spatialize()
  }
  testthat::expect_no_error(parse(file = path))

  testthat::skip_if_not_installed("ncdf4")
  testthat::skip_if_not_installed("nanoparquet")
  env <- new.env(parent = globalenv())
  sys.source(path, envir = env)

  default_gs <- function(fn) eval(formals(fn)$grid_source)[[1L]]
  testthat::expect_identical(default_gs(env$run_crop_spatialize), "centroid")
  testthat::expect_identical(
    default_gs(env$run_livestock_spatialize),
    "centroid"
  )
  testthat::expect_identical(
    default_gs(env$prepare_spatialize_all),
    "centroid"
  )

  tmp_in <- withr::local_tempdir()
  cent_fix <- tibble::tribble(
    ~lon,  ~lat,  ~area_code,
    0.25,  50.25, 68L,
    0.75,  50.25, 68L,
    1.25,  50.25, 79L
  )
  nanoparquet::write_parquet(
    cent_fix,
    file.path(tmp_in, "country_grid.parquet")
  )

  # Default centroid loads country_grid.parquet with explicit cell_area_frac = 1
  withr::local_envvar(c(WHEP_POLITY_FRACTION_PATH = NA))
  g_cent <- suppressMessages(env$.load_spatialize_grid(tmp_in))
  testthat::expect_identical(nrow(g_cent), 3L)
  testthat::expect_equal(g_cent$cell_area_frac, c(1, 1, 1))

  # Opt-in polity_fraction calls whep::build_cell_polity() and keeps true shares
  frac_fix <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~polity_frac, ~cell_area_ha,
    0.25,  50.25, 68L,        1.0,          198000,
    0.75,  50.25, 68L,        0.6,          198000,
    0.75,  50.25, 79L,        0.4,          198000,
    1.25,  50.25, 79L,        1.0,          198000
  )
  state <- new.env(parent = emptyenv())
  state$called <- 0L
  state$path_arg <- "UNSET"
  state$key_arg <- "UNSET"

  testthat::local_mocked_bindings(
    build_cell_polity = function(
      polity_fraction_path = NULL,
      area_key = "grid",
      ...
    ) {
      state$called <- state$called + 1L
      state$path_arg <- polity_fraction_path
      state$key_arg <- area_key
      frac_fix
    },
    .package = "whep"
  )

  g_frac <- suppressMessages(
    env$.load_spatialize_grid(tmp_in, grid_source = "polity_fraction")
  )
  testthat::expect_identical(state$called, 1L)
  testthat::expect_null(state$path_arg)
  testthat::expect_identical(state$key_arg, "grid")
  testthat::expect_identical(nrow(g_frac), 4L)
  testthat::expect_equal(g_frac$cell_area_frac, c(1.0, 0.6, 0.4, 1.0))
  testthat::expect_identical(g_frac$polity_frac, g_frac$cell_area_frac)

  testthat::expect_error(
    env$.load_spatialize_grid(tmp_in, grid_source = "invalid")
  )

  # Multi-polity border cell aggregation in livestock NetCDF writer sums rows
  # instead of overwriting and preserves all-NA cells.
  ls_dt <- data.table::data.table(
    year = c(2010L, 2010L, 2010L, 2010L),
    species_pft = c(1L, 1L, 1L, 2L),
    row = c(10L, 10L, 11L, 10L),
    col = c(20L, 20L, 20L, 20L),
    heads = c(120, 80, 50, NA_real_)
  )
  agg <- env$.aggregate_livestock_cell_var(ls_dt, "heads")
  data.table::setorder(agg, year, pft, row, col)
  testthat::expect_identical(nrow(agg), 3L)
  testthat::expect_equal(agg$value, c(200, 50, NA_real_))
})

testthat::test_that("run_crop_spatialize and run_livestock_spatialize work offline with polity_fraction", {
  path <- .prepare_spatialize_path()
  if (!nzchar(path)) {
    .skip_no_prepare_spatialize()
  }
  testthat::skip_if_not_installed("ncdf4")
  testthat::skip_if_not_installed("nanoparquet")

  env <- new.env(parent = globalenv())
  sys.source(path, envir = env)

  tmp_root <- withr::local_tempdir()
  in_dir <- file.path(tmp_root, "inputs")
  dir.create(in_dir, recursive = TRUE)

  cent_fix <- tibble::tribble(
    ~lon,  ~lat,  ~area_code,
    0.25,  50.25, 68L,
    0.75,  50.25, 68L,
    1.25,  50.25, 79L
  )
  frac_fix <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~polity_frac, ~cell_area_ha,
    0.25,  50.25, 68L,        1.0,          198000,
    0.75,  50.25, 68L,        0.5,          198000,
    0.75,  50.25, 79L,        0.5,          198000,
    1.25,  50.25, 79L,        1.0,          198000
  )
  country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
    2010L, 68L,        15L,             1000,               100,
    2010L, 79L,        56L,              600,                50
  )
  crop_patterns <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25,  50.25, 15L,             0.5,
    0.75,  50.25, 15L,             0.5,
    0.75,  50.25, 56L,             0.5,
    1.25,  50.25, 56L,             0.5
  )
  gridded_cropland <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha, ~irrigated_ha,
    0.25,  50.25, 2010L, 2000,         500,
    0.75,  50.25, 2010L, 2000,         500,
    1.25,  50.25, 2010L, 2000,         500
  )
  gridded_pasture <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
    0.25,  50.25, 2010L, 1000,        200,
    0.75,  50.25, 2010L, 1000,        200,
    1.25,  50.25, 2010L, 1000,        200
  )
  livestock_data <- tibble::tribble(
    ~year, ~area_code, ~species_group, ~heads, ~enteric_ch4_kt, ~manure_ch4_kt, ~manure_n2o_kt, ~manure_n_mg,
    2010L, 68L,        "cattle_dairy",  400,    40,              4,              0.4,            20,
    2010L, 79L,        "cattle_dairy",  600,    60,              6,              0.6,            30
  )

  nanoparquet::write_parquet(
    cent_fix,
    file.path(in_dir, "country_grid.parquet")
  )
  nanoparquet::write_parquet(
    country_areas,
    file.path(in_dir, "country_areas.parquet")
  )
  nanoparquet::write_parquet(
    crop_patterns,
    file.path(in_dir, "crop_patterns.parquet")
  )
  nanoparquet::write_parquet(
    gridded_cropland,
    file.path(in_dir, "gridded_cropland.parquet")
  )
  nanoparquet::write_parquet(
    gridded_pasture,
    file.path(in_dir, "gridded_pasture.parquet")
  )
  nanoparquet::write_parquet(
    livestock_data,
    file.path(in_dir, "livestock_country_data.parquet")
  )

  withr::local_envvar(c(WHEP_POLITY_FRACTION_PATH = NA))
  testthat::local_mocked_bindings(
    build_cell_polity = function(...) frac_fix,
    .package = "whep"
  )

  run_c <- file.path(tmp_root, "run_cent")
  run_f <- file.path(tmp_root, "run_frac")
  dir.create(run_c)
  dir.create(run_f)

  suppressMessages(suppressWarnings(
    env$run_crop_spatialize(
      run_dir = run_c,
      input_dir = in_dir,
      year_range = 2010L,
      n_workers = 1L,
      grid_source = "centroid"
    )
  ))
  suppressMessages(suppressWarnings(
    env$run_crop_spatialize(
      run_dir = run_f,
      input_dir = in_dir,
      year_range = 2010L,
      n_workers = 1L,
      grid_source = "polity_fraction"
    )
  ))

  nc_c <- ncdf4::nc_open(file.path(
    run_c,
    "lpjml_inputs",
    "landuse",
    "cft_default_cft_aggregation_30min_2010-2010.nc"
  ))
  on.exit(ncdf4::nc_close(nc_c), add = TRUE)
  nc_f <- ncdf4::nc_open(file.path(
    run_f,
    "lpjml_inputs",
    "landuse",
    "cft_default_cft_aggregation_30min_2010-2010.nc"
  ))
  on.exit(ncdf4::nc_close(nc_f), add = TRUE)

  testthat::expect_identical(
    ncdf4::ncatt_get(nc_c, 0, "whep_method_grid_source")$value,
    "centroid"
  )
  testthat::expect_identical(
    ncdf4::ncatt_get(nc_f, 0, "whep_method_grid_source")$value,
    "polity_fraction"
  )

  # Border cell (0.75, 50.25): under centroid, only area 68 (wheat, pft 1) is
  # present and area 79 (maize, pft 3) is 0. Under polity_fraction, maize
  # enters the border cell.
  grid_meta <- env$make_target_grid()
  row_b <- round((83.75 - 50.25) / 0.5) + 1L
  col_b <- round((0.75 + 179.75) / 0.5) + 1L
  maize_c <- ncdf4::ncvar_get(
    nc_c,
    "landuse",
    start = c(col_b, row_b, 3L, 1L),
    count = c(1L, 1L, 1L, 1L)
  )
  maize_f <- ncdf4::ncvar_get(
    nc_f,
    "landuse",
    start = c(col_b, row_b, 3L, 1L),
    count = c(1L, 1L, 1L, 1L)
  )
  testthat::expect_equal(as.numeric(maize_c), 0)
  testthat::expect_gt(as.numeric(maize_f), 0)

  # Livestock runner: border cell must SUM both polities' heads under
  # polity_fraction rather than overwrite, conserving all 1000 heads in NetCDF.
  suppressMessages(suppressWarnings(
    env$run_livestock_spatialize(
      run_dir = run_f,
      input_dir = in_dir,
      grid_source = "polity_fraction"
    )
  ))
  nc_ls <- ncdf4::nc_open(file.path(
    run_f,
    "lpjml_inputs",
    "livestock",
    "livestock_heads_2010-2010.nc"
  ))
  on.exit(ncdf4::nc_close(nc_ls), add = TRUE)
  testthat::expect_identical(
    ncdf4::ncatt_get(nc_ls, 0, "whep_method_grid_source")$value,
    "polity_fraction"
  )
  heads_arr <- ncdf4::ncvar_get(nc_ls, "heads")
  testthat::expect_equal(sum(heads_arr, na.rm = TRUE), 1000, tolerance = 1e-3)
  # Border cell receives 1/3 of 400 (area 68) + 1/3 of 600 (area 79) = 333.33
  border_heads <- heads_arr[col_b, row_b]
  testthat::expect_equal(as.numeric(border_heads), 1000 / 3, tolerance = 1e-3)
})


testthat::test_that("diagnose_grid_polity_shift handles duplicate cells, wide coords, and restricted access", {
  area_dup <- tibble::tribble(
    ~lon,  ~lat,  ~cropland_ha,
    0.25,  50.25, 400,
    0.25,  50.25, 600,
    0.75,  50.25, 500
  )
  cent <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,
    0.25,  50.25, "AAA-1900-2025",
    0.75,  50.25, "AAA-1900-2025"
  )
  frac <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    0.25,  50.25, "AAA-1900-2025", 1.0,
    0.75,  50.25, "AAA-1900-2025", 0.4,
    0.75,  50.25, "BBB-1900-2025", 0.6
  )

  d_cell <- whep::diagnose_grid_polity_shift(
    area_dup,
    cent,
    frac,
    basis = "cell"
  )
  testthat::expect_equal(d_cell$area_fraction, c(1200, 300), tolerance = 1e-12)
  testthat::expect_true(attr(d_cell, "summary")$mass_conserved)
  testthat::expect_null(attr(d_cell, ".internal.selfref"))
  testthat::expect_identical(whep::whep_data_access(d_cell), "unknown")

  # Fallback coordinate encoding for |lon| > 2000
  area_wide <- dplyr::mutate(area_dup, lon = .data$lon + 5000)
  cent_wide <- dplyr::mutate(cent, lon = .data$lon + 5000)
  frac_wide <- dplyr::mutate(frac, lon = .data$lon + 5000)
  d_wide <- whep::diagnose_grid_polity_shift(
    area_wide,
    cent_wide,
    frac_wide,
    basis = "cell"
  )
  testthat::expect_equal(d_wide, d_cell, tolerance = 1e-12)

  # Restricted provenance preserved alongside summary attribute
  r_area <- whep::whep_carry_access(
    dplyr::mutate(area_dup, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  d_res <- whep::diagnose_grid_polity_shift(r_area, cent, frac, basis = "cell")
  testthat::expect_s3_class(d_res, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(d_res), "restricted")
  testthat::expect_true(is.list(attr(d_res, "summary")))
  testthat::expect_true(attr(d_res, "summary")$mass_conserved)
})

testthat::test_that("diagnose_grid_polity_shift obeys accounting, order, weight-scale, and basis invariants", {
  area_cell <- tibble::tribble(
    ~lon,  ~lat,  ~cropland_ha, ~pasture_ha,
    0.25,  50.25, 1000,         200,
    0.75,  50.25,  500,         300,
    1.25,  50.25,  600,         400,
    1.75,  50.25,  250,         100
  )
  cent <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,
    0.25,  50.25, "AAA-1900-2025",
    0.75,  50.25, "AAA-1900-2025",
    1.25,  50.25, "BBB-1900-2025"
  )
  frac <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    0.25,  50.25, "AAA-1900-2025", 1.0,
    0.75,  50.25, "AAA-1900-2025", 0.6,
    0.75,  50.25, "BBB-1900-2025", 0.4,
    1.25,  50.25, "BBB-1900-2025", 0.7,
    1.25,  50.25, "CCC-1900-2025", 0.3
  )

  # Cell (1.75, 50.25) is ungridded on both grids; explicit area_col disambiguates.
  d_c <- whep::diagnose_grid_polity_shift(
    area_cell,
    cent,
    frac,
    area_col = "cropland_ha",
    reporting_polities = c("AAA-1900-2025", "DDD-1900-2025")
  )
  s_c <- attr(d_c, "summary")

  testthat::expect_equal(d_c$area_delta, d_c$area_fraction - d_c$area_centroid)
  testthat::expect_equal(
    d_c$border_area_delta,
    d_c$border_area_fraction - d_c$border_area_centroid
  )
  pos_c <- d_c$area_centroid > 0
  testthat::expect_equal(
    d_c$area_rel_delta[pos_c],
    d_c$area_delta[pos_c] / d_c$area_centroid[pos_c],
    tolerance = 1e-14
  )
  testthat::expect_true(all(is.na(d_c$area_rel_delta[!pos_c])))
  testthat::expect_equal(sum(d_c$area_centroid), s_c$total_area_centroid)
  testthat::expect_equal(sum(d_c$area_fraction), s_c$total_area_fraction)
  testthat::expect_equal(
    s_c$total_area_centroid + s_c$unallocated_area_centroid,
    s_c$total_area_input,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    s_c$total_area_fraction + s_c$unallocated_area_fraction,
    s_c$total_area_input,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    s_c$n_cells_centroid,
    s_c$n_cells_shared + s_c$n_cells_centroid_only
  )
  testthat::expect_identical(
    s_c$n_cells_fraction,
    s_c$n_cells_shared + s_c$n_cells_fraction_only
  )
  testthat::expect_identical(
    s_c$n_polities,
    s_c$n_polities_both +
      s_c$n_polities_gained +
      s_c$n_polities_lost +
      s_c$n_polities_zero_both
  )
  testthat::expect_equal(
    sum(d_c$equiv_cells_fraction),
    as.double(s_c$n_cells_fraction),
    tolerance = 1e-12
  )
  testthat::expect_lte(s_c$net_polity_shifted_area, s_c$total_shifted_area)

  # Row-order invariance across all inputs
  d_rev <- whep::diagnose_grid_polity_shift(
    area_cell[rev(seq_len(nrow(area_cell))), ],
    cent[rev(seq_len(nrow(cent))), ],
    frac[rev(seq_len(nrow(frac))), ],
    area_col = "cropland_ha",
    reporting_polities = c("DDD-1900-2025", "AAA-1900-2025")
  )
  testthat::expect_identical(d_rev, d_c)

  # Polity basis: uniform weights == constant cell_weights; scaling weights is invariant
  area_pol <- tibble::tribble(
    ~polity_code,    ~custom_ha,
    "AAA-1900-2025", 1000,
    "BBB-1900-2025",  600,
    "CCC-1900-2025",  300
  )
  w_const <- tibble::tribble(
    ~lon,  ~lat,  ~w,
    0.25,  50.25, 42,
    0.75,  50.25, 42,
    1.25,  50.25, 42
  )
  w_vary <- tibble::tribble(
    ~lon,  ~lat,  ~w,
    0.25,  50.25, 10,
    0.75,  50.25, 50,
    1.25,  50.25, 30
  )
  d_unif <- whep::diagnose_grid_polity_shift(
    area_pol,
    cent,
    frac,
    area_col = "custom_ha"
  )
  d_const <- whep::diagnose_grid_polity_shift(
    area_pol,
    cent,
    frac,
    area_col = "custom_ha",
    cell_weights = w_const
  )
  testthat::expect_equal(d_const, d_unif, tolerance = 1e-12)

  d_w1 <- whep::diagnose_grid_polity_shift(
    area_pol,
    cent,
    frac,
    area_col = "custom_ha",
    cell_weights = w_vary
  )
  d_w2 <- whep::diagnose_grid_polity_shift(
    area_pol,
    cent,
    frac,
    area_col = "custom_ha",
    cell_weights = dplyr::mutate(w_vary, w = .data$w * 11.5)
  )
  testthat::expect_equal(d_w2, d_w1, tolerance = 1e-12)

  # Explicit basis = "cell" and basis = "polity" disambiguate dual-key area_tbl
  both_tbl <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cropland_ha,
    0.25,  50.25, "AAA-1900-2025", 1000,
    0.75,  50.25, "AAA-1900-2025",  500,
    1.25,  50.25, "BBB-1900-2025",  600
  )
  d_exp_c <- whep::diagnose_grid_polity_shift(
    both_tbl,
    cent,
    frac,
    basis = "cell"
  )
  d_exp_p <- whep::diagnose_grid_polity_shift(
    both_tbl,
    cent,
    frac,
    basis = "polity"
  )
  testthat::expect_identical(attr(d_exp_c, "summary")$basis, "cell")
  testthat::expect_identical(attr(d_exp_p, "summary")$basis, "polity")
  testthat::expect_true(attr(d_exp_c, "summary")$mass_conserved)
  testthat::expect_true(attr(d_exp_p, "summary")$mass_conserved)

  # All four share aliases + double-valued integer area_code match identically
  cent_ac <- tibble::tribble(
    ~lon,  ~lat,  ~area_code,
    0.25,  50.25, 10.0,
    0.75,  50.25, 10.0
  )
  frac_ac_base <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~polity_frac,
    0.25,  50.25, 10L,        1.0,
    0.75,  50.25, 10L,        0.6,
    0.75,  50.25, 20L,        0.4
  )
  area_2 <- area_cell[seq_len(2L), c("lon", "lat", "cropland_ha")]
  ref_ac <- whep::diagnose_grid_polity_shift(
    area_2,
    cent_ac,
    frac_ac_base,
    reporting_polities = c(10.0, 99.0)
  )
  testthat::expect_identical(typeof(ref_ac$area_code), "integer")
  for (sc in c("cell_area_frac", "area_frac", "country_frac")) {
    f_alt <- frac_ac_base
    names(f_alt)[names(f_alt) == "polity_frac"] <- sc
    d_alt <- whep::diagnose_grid_polity_shift(
      area_2,
      cent_ac,
      f_alt,
      reporting_polities = c(10L, 99L)
    )
    testthat::expect_identical(d_alt, ref_ac)
  }
})

testthat::test_that("diagnose_grid_polity_shift handles 0-row grids, zero shares, 3x dups, tol clamp, and all-zero weights", {
  cent <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,
    0.25,  50.25, "AAA-1900-2025",
    0.75,  50.25, "AAA-1900-2025"
  )
  frac <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    0.25,  50.25, "AAA-1900-2025", 1.0,
    0.75,  50.25, "AAA-1900-2025", 0.6,
    0.75,  50.25, "BBB-1900-2025", 0.4
  )
  area_c <- tibble::tribble(
    ~lon,  ~lat,  ~cropland_ha,
    0.25,  50.25, 1000,
    0.75,  50.25,  500
  )
  area_p <- tibble::tribble(
    ~polity_code,    ~harvested_area_ha,
    "AAA-1900-2025", 1000,
    "BBB-1900-2025",  500
  )

  # Both grids 0-row (empty and non-empty area_tbl)
  d_00_e <- whep::diagnose_grid_polity_shift(
    area_c[0L, ],
    cent[0L, ],
    frac[0L, ]
  )
  testthat::expect_identical(nrow(d_00_e), 0L)
  testthat::expect_true(attr(d_00_e, "summary")$mass_conserved)

  d_00_a <- whep::diagnose_grid_polity_shift(area_c, cent[0L, ], frac[0L, ])
  testthat::expect_identical(nrow(d_00_a), 0L)
  testthat::expect_equal(
    attr(d_00_a, "summary")$unallocated_area_centroid,
    1500
  )
  testthat::expect_equal(
    attr(d_00_a, "summary")$unallocated_area_fraction,
    1500
  )

  # One grid 0-row exercises n_c == 0 and n_f == 0 branches in .sgp_pair_diff()
  d_0f_c <- whep::diagnose_grid_polity_shift(area_c, cent[0L, ], frac)
  testthat::expect_true(all(d_0f_c$coverage_status == "gained"))
  testthat::expect_equal(attr(d_0f_c, "summary")$added_grid_cell_area, 1500)
  testthat::expect_false(attr(d_0f_c, "summary")$mass_conserved)

  d_c0_c <- whep::diagnose_grid_polity_shift(area_c, cent, frac[0L, ])
  testthat::expect_true(all(d_c0_c$coverage_status == "lost"))
  testthat::expect_equal(attr(d_c0_c, "summary")$dropped_grid_cell_area, 1500)

  d_0f_p <- whep::diagnose_grid_polity_shift(area_p, cent[0L, ], frac)
  testthat::expect_identical(d_0f_p$coverage_status, c("gained", "gained"))
  testthat::expect_true(attr(d_0f_p, "summary")$mass_conserved)

  d_c0_p <- whep::diagnose_grid_polity_shift(area_p, cent, frac[0L, ])
  testthat::expect_identical(d_c0_p$coverage_status, c("lost", "zero_both"))
  testthat::expect_true(attr(d_c0_p, "summary")$mass_conserved)

  # Zero-share row on split cell is ignored in coverage; cell with ONLY 0-share fails conservation
  frac_z <- dplyr::bind_rows(
    frac,
    tibble::tibble(
      lon = 0.75,
      lat = 50.25,
      polity_code = "CCC-1900-2025",
      polity_frac = 0.0
    )
  )
  d_fz <- whep::diagnose_grid_polity_shift(area_c, cent, frac_z)
  ccc <- dplyr::filter(d_fz, .data$polity_code == "CCC-1900-2025")
  testthat::expect_identical(ccc$coverage_status, "zero_both")
  testthat::expect_identical(ccc$n_cells_fraction, 0L)
  testthat::expect_identical(ccc$n_split_cells, 0L)
  testthat::expect_true(attr(d_fz, "summary")$mass_conserved)

  frac_only0 <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AAA-1900-2025",
    polity_frac = 0.0
  )
  d_only0 <- whep::diagnose_grid_polity_shift(
    area_c[1L, ],
    cent[1L, ],
    frac_only0
  )
  testthat::expect_identical(d_only0$coverage_status, "lost")
  testthat::expect_equal(attr(d_only0, "summary")$max_share_sum_residual, 1)
  testthat::expect_false(attr(d_only0, "summary")$mass_conserved)

  # 3+ duplicate (lon, lat) rows in area_tbl and cell_weights sum cleanly
  area_dup3 <- tibble::tribble(
    ~lon,  ~lat,  ~cropland_ha,
    0.25,  50.25, 200,
    0.25,  50.25, 300,
    0.25,  50.25, 500,
    0.75,  50.25, 500
  )
  d_dup3 <- whep::diagnose_grid_polity_shift(area_dup3, cent, frac)
  testthat::expect_equal(d_dup3$area_centroid, c(1500, 0))
  testthat::expect_equal(d_dup3$area_fraction, c(1300, 200))

  w_dup3 <- tibble::tribble(
    ~lon,  ~lat,  ~w,
    0.25,  50.25, 10,
    0.25,  50.25, 20,
    0.25,  50.25, 70,
    0.75,  50.25, 200
  )
  d_wdup3 <- whep::diagnose_grid_polity_shift(
    area_p,
    cent,
    frac,
    cell_weights = w_dup3
  )
  # AAA weight: cell1 = 100*1 = 100, cell2 = 200*0.6 = 120 -> border = 120/220 * 1000
  testthat::expect_equal(
    d_wdup3$border_area_fraction[[1L]],
    1000 * 120 / 220,
    tolerance = 1e-12
  )

  # All-zero area_tbl, all-zero cell_weights, and 0-row cell_weights
  d_zero_a <- whep::diagnose_grid_polity_shift(
    dplyr::mutate(area_c, cropland_ha = 0),
    cent,
    frac
  )
  testthat::expect_true(all(is.na(d_zero_a$area_rel_delta)))
  testthat::expect_equal(attr(d_zero_a, "summary")$shifted_area_share, 0)
  testthat::expect_true(attr(d_zero_a, "summary")$mass_conserved)

  w_zero <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(50.25, 50.25),
    w = c(0, 0)
  )
  for (w_cur in list(w_zero, w_zero[0L, ])) {
    d_wz <- whep::diagnose_grid_polity_shift(
      area_p,
      cent,
      frac,
      cell_weights = w_cur
    )
    testthat::expect_equal(d_wz$area_centroid, c(0, 0))
    testthat::expect_equal(d_wz$area_fraction, c(0, 0))
    testthat::expect_equal(
      attr(d_wz, "summary")$unallocated_area_centroid,
      1500
    )
    testthat::expect_equal(
      attr(d_wz, "summary")$unallocated_area_fraction,
      1500
    )
    testthat::expect_true(attr(d_wz, "summary")$mass_conserved)
  }

  # Within-tol boundary shares clamp cleanly; mixed fast/slow coords + all-NA year work
  cent_tol <- dplyr::mutate(cent, cell_area_frac = 1 - 1e-9)
  frac_tol <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    0.25,  50.25, "AAA-1900-2025", 1 + 1e-9,
    0.75,  50.25, "AAA-1900-2025", 1.0,
    0.75,  50.25, "BBB-1900-2025", -1e-9
  )
  d_tol <- whep::diagnose_grid_polity_shift(area_c, cent_tol, frac_tol)
  testthat::expect_equal(d_tol$area_fraction, c(1500, 0), tolerance = 1e-12)
  testthat::expect_true(attr(d_tol, "summary")$mass_conserved)

  area_mix <- tibble::tribble(
    ~year,       ~lon,    ~lat,  ~cropland_ha,
    NA_integer_, 0.25,    50.25, 1000,
    NA_integer_, 5000.25, 50.25,  500
  )
  d_mix <- whep::diagnose_grid_polity_shift(area_mix, cent, frac)
  testthat::expect_equal(attr(d_mix, "summary")$total_area_centroid, 1000)
  testthat::expect_equal(attr(d_mix, "summary")$unallocated_area_centroid, 500)
})

testthat::test_that("diagnose_grid_polity_shift preserves data.table immutability and restricted access on every input", {
  area_p <- tibble::tribble(
    ~polity_code,    ~harvested_area_ha,
    "AAA-1900-2025", 1000,
    "BBB-1900-2025",  500
  )
  cent <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,
    0.25,  50.25, "AAA-1900-2025",
    0.75,  50.25, "AAA-1900-2025"
  )
  frac <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~polity_frac,
    0.25,  50.25, "AAA-1900-2025", 1.0,
    0.75,  50.25, "AAA-1900-2025", 0.6,
    0.75,  50.25, "BBB-1900-2025", 0.4
  )
  weights <- tibble::tribble(
    ~lon,  ~lat,  ~w,
    0.25,  50.25, 10,
    0.75,  50.25, 30
  )

  d_tbl <- whep::diagnose_grid_polity_shift(
    area_p,
    cent,
    frac,
    cell_weights = weights
  )
  dt_a <- data.table::as.data.table(area_p)
  dt_c <- data.table::as.data.table(cent)
  dt_f <- data.table::as.data.table(frac)
  dt_w <- data.table::as.data.table(weights)
  snap <- lapply(list(dt_a, dt_c, dt_f, dt_w), serialize, connection = NULL)

  d_dt <- whep::diagnose_grid_polity_shift(
    dt_a,
    dt_c,
    dt_f,
    cell_weights = dt_w
  )
  testthat::expect_identical(
    lapply(list(dt_a, dt_c, dt_f, dt_w), serialize, connection = NULL),
    snap
  )
  testthat::expect_identical(d_dt, d_tbl)
  testthat::expect_null(attr(d_dt, ".internal.selfref"))

  # Restricted provenance on centroid_grid, fraction_grid, or cell_weights
  # propagates to output alongside summary attribute and blocks publication.
  mark_r <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  for (src_nm in c("area", "cent", "frac", "weights", "weights_col")) {
    d_r <- whep::diagnose_grid_polity_shift(
      if (identical(src_nm, "area")) mark_r(area_p) else area_p,
      if (identical(src_nm, "cent")) mark_r(cent) else cent,
      if (identical(src_nm, "frac")) mark_r(frac) else frac,
      cell_weights = if (identical(src_nm, "weights")) {
        mark_r(weights)
      } else if (identical(src_nm, "weights_col")) {
        dplyr::mutate(weights, data_access = "restricted")
      } else {
        weights
      }
    )
    testthat::expect_s3_class(d_r, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(d_r), "restricted")
    testthat::expect_true(is.list(attr(d_r, "summary")))
    testthat::expect_error(
      whep::whep_assert_publishable(d_r),
      class = "whep_restricted_publish"
    )
  }
})

testthat::test_that("diagnose_grid_polity_shift rejects malformed coords, geo keys, tol, area_col, and weights", {
  area_c <- tibble::tibble(lon = 0.25, lat = 50.25, cropland_ha = 100)
  area_p <- tibble::tibble(
    polity_code = "AAA-1900-2025",
    harvested_area_ha = 100
  )
  cent <- tibble::tibble(lon = 0.25, lat = 50.25, polity_code = "AAA-1900-2025")
  frac <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AAA-1900-2025",
    polity_frac = 1.0
  )

  # Invalid tol values and non-data-frame grid/weight arguments
  for (bad_tol in list(0, NA_real_, Inf, "1e-6", c(1e-6, 1e-5))) {
    testthat::expect_error(
      whep::diagnose_grid_polity_shift(area_c, cent, frac, tol = bad_tol),
      class = "whep_grid_diag_schema"
    )
  }
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_c, "bad", frac),
    class = "whep_grid_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_c, cent, "bad"),
    class = "whep_grid_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_p, cent, frac, cell_weights = "bad"),
    class = "whep_grid_diag_schema"
  )

  # Missing / invalid coords, missing geo/basis columns, and invalid area_col
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(
      tibble::tibble(cropland_ha = 100),
      cent,
      frac
    ),
    class = "whep_grid_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_p, cent, frac, basis = "cell"),
    class = "whep_grid_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_c, cent, frac, basis = "polity"),
    class = "whep_grid_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(
      tibble::tibble(lon = 0.25, lat = 50.25, foo = 100),
      cent,
      frac
    ),
    class = "whep_grid_diag_area_col"
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_c, cent, frac, area_col = ""),
    class = "whep_grid_diag_area_col"
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_c, cent, frac, area_col = 123),
    class = "whep_grid_diag_area_col"
  )

  # NA / Inf / non-numeric coords and missing lat column
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(
      area_c,
      dplyr::select(cent, -"lat"),
      frac
    ),
    class = "whep_grid_diag_schema"
  )
  for (bad_coord in list(NA_real_, Inf, NaN, "0.25")) {
    testthat::expect_error(
      whep::diagnose_grid_polity_shift(
        tibble::tibble(lon = bad_coord, lat = 50.25, cropland_ha = 100),
        cent,
        frac
      ),
      class = "whep_grid_diag_schema"
    )
    testthat::expect_error(
      whep::diagnose_grid_polity_shift(
        tibble::tibble(lon = 0.25, lat = bad_coord, cropland_ha = 100),
        cent,
        frac
      ),
      class = "whep_grid_diag_schema"
    )
  }

  # Invalid polity_code, area_code, reporting_polities, area values, and shares
  for (bad_pol in list(NA_character_, "   ", 123L)) {
    testthat::expect_error(
      whep::diagnose_grid_polity_shift(
        area_c,
        tibble::tibble(lon = 0.25, lat = 50.25, polity_code = bad_pol),
        frac
      ),
      class = "whep_grid_diag_schema"
    )
  }
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(
      area_c,
      cent,
      frac,
      reporting_polities = c("AAA-1900-2025", "")
    ),
    class = "whep_grid_diag_schema"
  )
  frac_ac <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 1L,
    polity_frac = 1
  )
  for (bad_ac in list(10.5, NA_integer_, Inf, "10")) {
    testthat::expect_error(
      whep::diagnose_grid_polity_shift(
        area_c,
        tibble::tibble(lon = 0.25, lat = 50.25, area_code = bad_ac),
        frac_ac
      ),
      class = "whep_grid_diag_schema"
    )
  }
  for (bad_a in list(NA_real_, NaN, Inf, "100")) {
    testthat::expect_error(
      whep::diagnose_grid_polity_shift(
        tibble::tibble(lon = 0.25, lat = 50.25, cropland_ha = bad_a),
        cent,
        frac
      ),
      class = "whep_grid_diag_invalid_area"
    )
  }
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(
      area_c,
      cent,
      dplyr::select(frac, -"polity_frac")
    ),
    class = "whep_grid_diag_missing_share"
  )
  for (bad_sh in list(NA_real_, NaN, Inf, -0.05)) {
    testthat::expect_error(
      whep::diagnose_grid_polity_shift(
        area_c,
        cent,
        dplyr::mutate(frac, polity_frac = bad_sh)
      ),
      class = "whep_grid_diag_invalid_share"
    )
  }

  # Invalid cell_weights: 0 numeric cols, 2 numeric cols, multi-year, negative/NA
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(
      area_p,
      cent,
      frac,
      cell_weights = tibble::tibble(lon = 0.25, lat = 50.25, tag = "x")
    ),
    class = "whep_grid_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(
      area_p,
      cent,
      frac,
      cell_weights = tibble::tibble(lon = 0.25, lat = 50.25, w1 = 1, w2 = 2)
    ),
    class = "whep_grid_diag_schema"
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(
      area_p,
      cent,
      frac,
      cell_weights = tibble::tribble(
        ~year, ~lon, ~lat,  ~w,
        2010L, 0.25, 50.25, 1,
        2011L, 0.25, 50.25, 2
      )
    ),
    class = "whep_grid_diag_multi_year"
  )
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(
      area_p,
      cent,
      frac,
      cell_weights = tibble::tibble(lon = 0.25, lat = 50.25, w = -1)
    ),
    class = "whep_grid_diag_invalid_area"
  )
})

testthat::test_that("diagnose_grid_polity_shift normalizes -0.0 in slow coordinate encoding (S1)", {
  # Anchor coordinate > 2000 triggers the slow sprintf() path; -1e-9 must match 0
  area_c <- tibble::tribble(
    ~lon,   ~lat, ~cropland_ha,
    2500.0, 50.0, 400,
    0.0,    0.0,  600
  )
  cent <- tibble::tribble(
    ~lon,   ~lat,  ~polity_code,
    2500.0, 50.0,  "AAA-1900-2025",
    -1e-9,  -1e-9, "AAA-1900-2025"
  )
  frac <- tibble::tribble(
    ~lon,   ~lat, ~polity_code,    ~polity_frac,
    2500.0, 50.0, "AAA-1900-2025", 1.0,
    0.0,    0.0,  "AAA-1900-2025", 0.5,
    0.0,    0.0,  "BBB-1900-2025", 0.5
  )

  d <- whep::diagnose_grid_polity_shift(area_c, cent, frac)
  sm <- attr(d, "summary")
  testthat::expect_identical(sm$n_cells_shared, 2L)
  testthat::expect_identical(sm$n_cells_centroid_only, 0L)
  testthat::expect_identical(sm$n_cells_fraction_only, 0L)
  testthat::expect_true(sm$mass_conserved)
  testthat::expect_equal(sm$total_area_centroid, 1000)
  testthat::expect_equal(sm$total_area_fraction, 1000)
  testthat::expect_equal(sm$total_shifted_area, 300)
})

testthat::test_that("diagnose_grid_polity_shift rejects multi-year centroid_grid and fraction_grid (S2)", {
  area_c <- tibble::tribble(
    ~year, ~lon, ~lat,  ~cropland_ha,
    2010L, 0.25, 50.25, 100,
    2010L, 0.75, 50.25, 200
  )
  cent_1y <- tibble::tribble(
    ~year, ~lon, ~lat,  ~polity_code,
    2010L, 0.25, 50.25, "AAA-1900-2025",
    2010L, 0.75, 50.25, "BBB-1900-2025"
  )
  frac_1y <- tibble::tribble(
    ~year, ~lon, ~lat,  ~polity_code,    ~polity_frac,
    2010L, 0.25, 50.25, "AAA-1900-2025", 1.0,
    2010L, 0.75, 50.25, "BBB-1900-2025", 1.0
  )

  # Single-year grids succeed cleanly
  d_ok <- whep::diagnose_grid_polity_shift(area_c, cent_1y, frac_1y)
  testthat::expect_true(attr(d_ok, "summary")$mass_conserved)

  # Multi-year centroid_grid (even with disjoint cells) aborts as multi-year
  cent_2y <- dplyr::mutate(cent_1y, year = c(2010L, 2011L))
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_c, cent_2y, frac_1y),
    class = "whep_grid_diag_multi_year"
  )

  # Multi-year fraction_grid (even with disjoint cells) aborts as multi-year
  frac_2y <- dplyr::mutate(frac_1y, year = c(2010L, 2011L))
  testthat::expect_error(
    whep::diagnose_grid_polity_shift(area_c, cent_1y, frac_2y),
    class = "whep_grid_diag_multi_year"
  )
})

testthat::test_that("diagnose_grid_polity_shift rejects 32-bit overflow area_code without warnings", {
  area_c <- tibble::tibble(lon = 0.25, lat = 0.25, area_ha = 100)
  for (bad_ac in c(3e9, -3e9)) {
    cent <- tibble::tibble(lon = 0.25, lat = 0.25, area_code = bad_ac)
    frac <- tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      area_code = bad_ac,
      polity_frac = 1
    )
    testthat::expect_no_warning(testthat::expect_error(
      whep::diagnose_grid_polity_shift(
        area_c,
        cent,
        frac,
        area_col = "area_ha"
      ),
      class = "whep_grid_diag_schema"
    ))
  }
})
