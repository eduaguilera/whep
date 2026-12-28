.nbx_actual <- function(values, indicator = "surplus", year = 2015L) {
  out <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    area_code = seq_along(values),
    item_cbs_code = 2500L + seq_along(values),
    year = year,
    area_ha = 50,
    surplus_n_t = values,
    n_input_std_t = values,
    production_n_t = abs(values)
  )
  if (indicator == "total_input") {
    out$surplus_n_t <- values - 1
  }
  out
}

.nbx_boundary <- function(
  critical_kgn_ha = 50,
  source_land_area_ha = 100,
  image_region = 11L,
  critical_value_present = TRUE
) {
  tibble::tibble(
    cell_id = 129961L,
    source_row = 180L,
    source_col = 361L,
    lon = 0.25,
    lat = 0.25,
    source_land_area_ha = source_land_area_ha,
    critical_kgn_ha = if (critical_value_present) critical_kgn_ha else NA_real_,
    image_region = image_region,
    indicator = "surplus",
    impact_scope = "mi",
    land_class = "ara",
    allocation_scenario = "yield_gap",
    critical_reference_year = 2010L,
    source_record = "6395016",
    source_version = "1.0",
    source_doi = "10.5281/zenodo.6395016",
    source_archive_md5 = "d6b4bf88e9b140bd25a147396e371733"
  )
}

.nbx_run <- function(
  values,
  critical_kgn_ha = 50,
  indicator = "surplus",
  resolution = "grid",
  boundary = NULL
) {
  if (is.null(boundary)) {
    boundary <- .nbx_boundary(critical_kgn_ha)
  }
  boundary$indicator <- indicator
  metric <- if (identical(indicator, "total_input")) "input" else indicator
  whep::build_n_boundary_exceedance(
    surplus = .nbx_actual(values, indicator),
    critical = boundary,
    metric = metric,
    land_use = "ara",
    impact_scope = "mi",
    allocation_scenario = "yield_gap",
    resolution = resolution,
    actual_year = 2015L,
    critical_reference_year = 2010L
  )
}

testthat::test_that("one cell allowance is consumed after crop aggregation", {
  out <- .nbx_run(c(4, 4), indicator = "total_input")
  testthat::expect_equal(unique(out$cell_actual_n_t), 8)
  testthat::expect_equal(unique(out$cell_critical_n_t), 5)
  testthat::expect_equal(unique(out$cell_positive_overshoot_n_t), 3)
  testthat::expect_equal(out$pressure_share, c(0.5, 0.5))
  testthat::expect_equal(out$crop_critical_n_t, c(2.5, 2.5))
  testthat::expect_equal(out$exceedance_n_t, c(1.5, 1.5))
  testthat::expect_equal(sum(out$crop_critical_n_t), 5)
  testthat::expect_equal(sum(out$exceedance_n_t), 3)
})

testthat::test_that("the old per-crop-full-allowance result is rejected", {
  out <- .nbx_run(c(4, 4), indicator = "total_input")
  old_per_crop_overshoot <- sum(pmax(c(4, 4) - 5, 0))
  testthat::expect_equal(old_per_crop_overshoot, 0)
  testthat::expect_equal(sum(out$exceedance_n_t), 3)
  testthat::expect_false(isTRUE(all.equal(
    sum(out$exceedance_n_t),
    old_per_crop_overshoot
  )))
})

testthat::test_that("signed surplus shares retain negative contributions", {
  out <- .nbx_run(c(8, -2))
  testthat::expect_equal(out$pressure_share, c(8 / 6, -2 / 6))
  testthat::expect_equal(out$crop_critical_n_t, c(20 / 3, -5 / 3))
  testthat::expect_equal(out$signed_margin_n_t, c(4 / 3, -1 / 3))
  testthat::expect_equal(out$exceedance_n_t, c(4 / 3, -1 / 3))
  testthat::expect_equal(sum(out$signed_margin_n_t), 1)
  testthat::expect_equal(sum(out$exceedance_n_t), 1)
})

testthat::test_that("near-zero signed surplus is preserved as a residual", {
  out <- .nbx_run(c(1, -0.999999999), critical_kgn_ha = -10)
  crops <- dplyr::filter(
    out,
    .data$attribution_record_type == "crop_allocation"
  )
  residual <- dplyr::filter(
    out,
    .data$attribution_record_type == "cell_residual"
  )
  testthat::expect_true(all(is.na(crops$pressure_share)))
  testthat::expect_true(all(
    crops$attribution_status == "undefined_near_zero_denominator"
  ))
  testthat::expect_equal(
    sum(crops$crop_critical_n_t) + residual$unallocated_critical_n_t,
    unique(out$cell_critical_n_t),
    tolerance = 1e-7
  )
  testthat::expect_equal(
    sum(crops$exceedance_n_t) + residual$unallocated_positive_overshoot_n_t,
    unique(out$cell_positive_overshoot_n_t),
    tolerance = 1e-7
  )
})

testthat::test_that("zero pressure with a zero allowance has a zero allocation", {
  out <- .nbx_run(c(1, -1), critical_kgn_ha = 0)
  crops <- dplyr::filter(
    out,
    .data$attribution_record_type == "crop_allocation"
  )
  residual <- dplyr::filter(
    out,
    .data$attribution_record_type == "cell_residual"
  )
  testthat::expect_true(all(is.na(crops$pressure_share)))
  testthat::expect_equal(crops$crop_critical_n_t, c(0, 0))
  testthat::expect_equal(crops$signed_margin_n_t, c(0, 0))
  testthat::expect_equal(residual$unallocated_signed_margin_n_t, 0)
  testthat::expect_true(all(
    out$attribution_state == "undefined_zero_denominator"
  ))
})

testthat::test_that("consequential zero denominators expose exact residuals", {
  surplus <- .nbx_run(c(1, -1), critical_kgn_ha = -20)
  total_input <- .nbx_run(
    c(0, 0),
    critical_kgn_ha = 50,
    indicator = "total_input"
  )
  surplus_residual <- dplyr::filter(
    surplus,
    .data$attribution_record_type == "cell_residual"
  )
  input_residual <- dplyr::filter(
    total_input,
    .data$attribution_record_type == "cell_residual"
  )
  testthat::expect_equal(surplus_residual$unallocated_critical_n_t, -2)
  testthat::expect_equal(surplus_residual$unallocated_signed_margin_n_t, 2)
  testthat::expect_equal(
    surplus_residual$unallocated_positive_overshoot_n_t,
    2
  )
  testthat::expect_equal(input_residual$unallocated_critical_n_t, 5)
  testthat::expect_equal(input_residual$unallocated_signed_margin_n_t, -5)
  testthat::expect_equal(input_residual$unallocated_positive_overshoot_n_t, 0)
})

testthat::test_that("negative critical values retain restoration overshoot", {
  out <- .nbx_run(c(3, 1), critical_kgn_ha = -20)
  testthat::expect_equal(unique(out$cell_critical_n_t), -2)
  testthat::expect_equal(unique(out$cell_signed_margin_n_t), 6)
  testthat::expect_equal(unique(out$cell_positive_overshoot_n_t), 6)
  testthat::expect_equal(sum(out$exceedance_n_t), 6)
})

testthat::test_that("missing actual and boundary-domain states remain distinct", {
  missing_actual <- .nbx_run(c(NA_real_, 1))
  testthat::expect_true(all(missing_actual$coverage_state == "missing_actual"))
  testthat::expect_true(all(is.na(missing_actual$exceedance_n_t)))

  out_of_domain <- .nbx_boundary(critical_value_present = FALSE)
  out_of_domain$critical_state <- "out_of_domain"
  missing_critical <- .nbx_boundary(critical_value_present = FALSE)
  missing_critical$critical_state <- "missing_critical"
  testthat::expect_true(all(
    .nbx_run(c(1, 1), boundary = out_of_domain)$coverage_state ==
      "out_of_domain"
  ))
  testthat::expect_true(all(
    .nbx_run(c(1, 1), boundary = missing_critical)$coverage_state ==
      "missing_critical"
  ))

  zero_land <- .nbx_boundary(source_land_area_ha = 0)
  testthat::expect_true(all(
    .nbx_run(c(1, 1), boundary = zero_land)$coverage_state == "zero_land"
  ))
})

testthat::test_that("IMAGE aggregation is keyed by source cell", {
  actual <- dplyr::bind_rows(
    .nbx_actual(c(4, 1)),
    dplyr::mutate(.nbx_actual(c(2, 3)), lon = 0.75)
  ) |>
    dplyr::mutate(area_code = 1L)
  boundary <- dplyr::bind_rows(
    .nbx_boundary(image_region = 11L),
    dplyr::mutate(
      .nbx_boundary(image_region = 20L),
      cell_id = 129962L,
      source_col = 362L,
      lon = 0.75
    )
  )
  out <- whep::build_n_boundary_exceedance(
    actual,
    boundary,
    resolution = "image_region",
    actual_year = 2015L,
    critical_reference_year = 2010L
  )
  testthat::expect_setequal(out$image_region, c(11L, 20L))
  testthat::expect_equal(sum(out$actual_n_t), 10)
})

testthat::test_that("fractional polity rows conserve the source-cell result", {
  actual <- .nbx_actual(c(3, 2)) |>
    dplyr::mutate(area_code = c(1L, 2L), item_cbs_code = 2511L)
  grid <- whep::build_n_boundary_exceedance(
    actual,
    .nbx_boundary(),
    actual_year = 2015L,
    critical_reference_year = 2010L
  )
  country <- whep::build_n_boundary_exceedance(
    actual,
    .nbx_boundary(),
    resolution = "country",
    actual_year = 2015L,
    critical_reference_year = 2010L
  )
  testthat::expect_equal(sum(grid$actual_n_t), 5)
  testthat::expect_equal(sum(country$actual_n_t), 5)
  testthat::expect_equal(sum(country$exceedance_n_t), 0)
})

testthat::test_that("fixed-reference provenance is explicit", {
  out <- .nbx_run(c(4, 4), indicator = "total_input")
  testthat::expect_true(all(out$actual_year == 2015L))
  testthat::expect_true(all(out$critical_reference_year == 2010L))
  testthat::expect_true(all(out$allocation_scenario == "yield_gap"))
  testthat::expect_true(all(out$indicator == "total_input"))
  testthat::expect_true(all(out$urban_treatment == "included_provisional"))
  testthat::expect_true(all(out$land_scope_status == "provisional"))
})

testthat::test_that("comparison years must be supplied explicitly", {
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      .nbx_actual(c(1, 1)),
      .nbx_boundary(),
      critical_reference_year = 2010L
    ),
    "actual_year.*explicit"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      .nbx_actual(c(1, 1)),
      .nbx_boundary(),
      actual_year = 2015L
    ),
    "critical_reference_year.*explicit"
  )
})

testthat::test_that("unsupported grid modes hard-error before calculation", {
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surplus = tibble::tibble(),
      critical = tibble::tibble(),
      allocation_scenario = "no_increase"
    ),
    "no-increase|no_increase|upstream"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surplus = tibble::tibble(),
      critical = tibble::tibble(),
      metric = "new_fixation"
    ),
    "new.fixation|new_fixation|surface"
  )
})

testthat::test_that("off-grid coordinates and duplicate boundary keys abort", {
  off_grid <- dplyr::mutate(.nbx_actual(c(1, 1)), lon = 0.3)
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      off_grid,
      .nbx_boundary(),
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    "0.5-degree|cell centre|aligned"
  )
  duplicated <- dplyr::bind_rows(.nbx_boundary(), .nbx_boundary())
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      .nbx_actual(c(1, 1)),
      duplicated,
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    "unique|duplicate|cell"
  )
})

testthat::test_that("build_n_boundary_exceedance example uses the real path", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::build_n_boundary_exceedance(example = TRUE)
  testthat::expect_s3_class(out, "tbl_df")
  pointblank::expect_col_exists(
    out,
    c(
      "cell_id",
      "item_cbs_code",
      "crop_critical_n_t",
      "signed_margin_n_t",
      "exceedance_n_t",
      "critical_reference_year"
    )
  )
})

# The land class decides which crop rows enter the cell aggregate at all, so it
# decides every number downstream of it. `"igl"` is new here and the old
# per-crop file's grass-scope guard did not survive the rewrite.
.nbx_run_scope <- function(land_class) {
  actual <- .nbx_actual(c(4, 4), indicator = "total_input")
  actual$item_cbs_code <- c(2501L, 3000L)
  boundary <- .nbx_boundary()
  boundary$indicator <- "total_input"
  boundary$land_class <- land_class
  whep::build_n_boundary_exceedance(
    surplus = actual,
    critical = boundary,
    metric = "input",
    land_use = land_class,
    impact_scope = "mi",
    allocation_scenario = "yield_gap",
    resolution = "grid",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    # This test is about which rows enter one cell aggregate; the grassland
    # split, the default under "all", is tested below on its own fixtures.
    grassland_split = "none"
  )
}

testthat::test_that("the land class selects which crop rows are compared", {
  arable <- .nbx_run_scope("ara")
  testthat::expect_equal(arable$item_cbs_code, 2501L)
  testthat::expect_equal(unique(arable$cell_actual_n_t), 4)

  grass <- .nbx_run_scope("igl")
  testthat::expect_equal(grass$item_cbs_code, 3000L)
  testthat::expect_equal(unique(grass$cell_actual_n_t), 4)

  # "all" is the sensitivity scope: it keeps both, so the one allowance is
  # spread over twice the pressure rather than being consumed twice.
  both <- .nbx_run_scope("all")
  testthat::expect_equal(sort(both$item_cbs_code), c(2501L, 3000L))
  testthat::expect_equal(unique(both$cell_actual_n_t), 8)
  testthat::expect_equal(sum(both$crop_critical_n_t), 5)
})

.nbx_run_no_crop <- function(values, indicator = "total_input") {
  actual <- .nbx_actual(values, indicator = indicator)
  actual$item_cbs_code <- c(2501L, NA_integer_)
  boundary <- .nbx_boundary()
  boundary$indicator <- indicator
  metric <- if (identical(indicator, "total_input")) "input" else indicator
  whep::build_n_boundary_exceedance(
    surplus = actual,
    critical = boundary,
    metric = metric,
    land_use = "ara",
    impact_scope = "mi",
    allocation_scenario = "yield_gap",
    resolution = "grid",
    actual_year = 2015L,
    critical_reference_year = 2010L
  )
}

testthat::test_that("a row naming no crop cannot enter the cell aggregate", {
  out <- suppressWarnings(.nbx_run_no_crop(c(4, 4)))
  testthat::expect_equal(out$item_cbs_code, 2501L)
  testthat::expect_equal(unique(out$cell_actual_n_t), 4)
})

testthat::test_that("crop-less pressure leaving is reported, not silent", {
  # The exclusion is defensible -- a row that names no crop cannot meet a
  # critical allowance. Letting an is.na() decide it without naming the mass
  # is not (#1173): 4 t of the cell's 8 t of pressure leaves here, and every
  # denominator below is computed without it.
  testthat::expect_warning(
    .nbx_run_no_crop(c(4, 4)),
    class = "whep_nbx_no_crop_mass"
  )
  testthat::expect_warning(.nbx_run_no_crop(c(4, 4)), "4 t N")
})

testthat::test_that("a zero-mass crop-less row is reported as no loss", {
  # The shape a gridded build_nitrogen_balance() actually produces: the row
  # exists (its output-term full join manufactured it) and carries nothing.
  # It is still named, so "nothing was dropped" is a statement rather than an
  # absence of one.
  testthat::expect_message(
    .nbx_run_no_crop(c(4, 0)),
    class = "whep_nbx_no_crop_dropped"
  )
  testthat::expect_no_warning(suppressMessages(.nbx_run_no_crop(c(4, 0))))
  out <- suppressMessages(.nbx_run_no_crop(c(4, 0)))
  testthat::expect_equal(out$item_cbs_code, 2501L)
})

testthat::test_that("an all-crop actual pressure reports nothing", {
  testthat::expect_no_message(.nbx_run(c(4, 4)))
  testthat::expect_no_warning(.nbx_run(c(4, 4)))
})

# Backs the NEWS claim about which way the numbers moved. For a non-negative
# pressure the cell form can only report at least as much overshoot as the old
# per-crop form, because the old one subtracted a fresh copy of the allowance
# for every crop. Asserted as an invariant over a sweep rather than on one
# hand-picked cell.
testthat::test_that("cell-first input overshoot never falls below per-crop", {
  cases <- list(
    list(values = c(4, 4), critical = 50),
    list(values = c(9, 1), critical = 50),
    list(values = c(3, 3, 3), critical = 50),
    list(values = c(0, 0), critical = 50),
    list(values = c(20, 1), critical = 10),
    list(values = c(1, 1), critical = 200)
  )
  margins <- purrr::map_dbl(cases, function(case) {
    out <- .nbx_run(
      case$values,
      critical_kgn_ha = case$critical,
      indicator = "total_input"
    )
    allowance <- unique(out$cell_critical_n_t)
    old <- sum(pmax(case$values - allowance, 0))
    sum(out$exceedance_n_t) - old
  })
  testthat::expect_true(all(margins >= -1e-9))
  # And it is a real difference somewhere, not a vacuous inequality.
  testthat::expect_true(any(margins > 1e-9))
})

# ---- Intensive/extensive grassland split (issue #1285) ---------------------
#
# Fixtures: helper_nbx_grassland_split.R (cells A-G, described there).
# Goldens: helper_nbx_grassland_golden.R, captured from the code before the
# split existed. Expected split values below are derived by hand from the
# fixture numbers, in t N unless stated.

.gs_split <- function(resolution = "cell", metric = "surplus", ...) {
  build <- \() {
    suppressMessages(.gs_run(
      resolution,
      metric = metric,
      grassland = .gs_grassland(metric = metric),
      ...
    ))
  }
  .gs_shared(build, "split", resolution, metric, ...)
}

# A default build (no extra arguments) is made once per run through
# helper_n_balance.R's memo and shared by the tests that only read it (#1349);
# a call with any extra argument builds afresh. The last test checks no test
# mutated a shared copy.
.gs_shared <- function(build, mode, resolution, metric, ...) {
  if (...length() > 0L) {
    return(build())
  }
  memo_n_fixture(paste("nbx", mode, resolution, metric, sep = "_"), build)
}

.gs_cell <- function(out, cell) {
  dplyr::filter(out, .data$cell_id == .gs_cell_id(cell))
}

# `out` must equal the golden on every golden column, and carry only the
# split's columns besides, empty and stamped "none". The goldens predate the
# negative-critical clamp and binding threshold (#1290) too, so their columns
# are also extra: at the default "keep" and with no binding table,
# `source_critical_kgn_ha` equals `critical_kgn_ha` and both binding columns
# are empty.
.gs_expect_golden <- function(out, golden, grain = c("cell", "grid", "agg")) {
  grain <- match.arg(grain)
  # The goldens were captured on x86-64 Windows; arm64 macOS differs in the
  # last bit (e.g. 10.5882352941176467 vs ...485), so compare to 1e-12
  # relative rather than bit for bit. Any real change is orders larger.
  testthat::expect_equal(
    tibble::as_tibble(out[names(golden)]),
    golden,
    tolerance = 1e-12
  )
  # The goldens also predate the rainfed/irrigated comparison (#1345): its
  # columns are extra, empty under the default "netted", which is stamped.
  stamps <- c(
    "method_grassland_split",
    "grassland_split",
    "negative_critical",
    "regime_comparison"
  )
  critical_cols <- c(
    "binding_threshold",
    "binding_matches_mi",
    "source_critical_kgn_ha",
    "negative_critical"
  )
  regime_cols <- c(whep:::.nbx_regime_output_cols(), "regime_comparison")
  expected_extra <- switch(
    grain,
    cell = c(
      whep:::.nbx_split_output_cols(),
      "grassland_split",
      critical_cols,
      regime_cols
    ),
    grid = c(
      whep:::.nbx_split_output_cols(),
      "grassland_split",
      "boundary_component",
      critical_cols,
      regime_cols,
      "water_regime",
      "regime_actual_n_t",
      "regime_critical_n_t",
      "regime_positive_overshoot_n_t"
    ),
    agg = stamps
  )
  extra <- setdiff(names(out), names(golden))
  testthat::expect_setequal(extra, expected_extra)
  testthat::expect_true(all(out$method_grassland_split == "none"))
  testthat::expect_true(all(out$grassland_split == "none"))
  testthat::expect_true(all(out$negative_critical == "keep"))
  testthat::expect_true(all(out$regime_comparison == "netted"))
  if (grain != "agg") {
    testthat::expect_identical(out$source_critical_kgn_ha, out$critical_kgn_ha)
  }
  empty <- setdiff(extra, c(stamps, "source_critical_kgn_ha"))
  testthat::expect_true(all(is.na(as.matrix(out[empty]))))
}

.gs_none <- function(resolution, ...) {
  build <- \() .gs_run(resolution, grassland_split = "none", ...)
  .gs_shared(build, "none", resolution, "surplus", ...)
}

testthat::test_that("grassland_split = 'none' reproduces the unsplit output", {
  .gs_expect_golden(.gs_none("cell"), .gs_golden_cell_all_surplus(), "cell")
  .gs_expect_golden(.gs_none("grid"), .gs_golden_grid_all_surplus(), "grid")
  .gs_expect_golden(
    .gs_none("country"),
    .gs_golden_country_all_surplus(),
    "agg"
  )
  .gs_expect_golden(
    .gs_none("grid", metric = "input"),
    .gs_golden_grid_all_input(),
    "grid"
  )
  # The inputs of the split are ignored when it is switched off.
  .gs_expect_golden(
    .gs_none("grid", grassland = .gs_grassland()),
    .gs_golden_grid_all_surplus(),
    "grid"
  )
})

testthat::test_that("the split leaves 'ara' and 'igl' exactly unchanged", {
  # Default grassland_split, no grassland inputs: the split is not applied.
  .gs_expect_golden(
    .gs_run("grid", land_use = "ara"),
    .gs_golden_grid_ara_surplus(),
    "grid"
  )
  .gs_expect_golden(
    .gs_run("cell", land_use = "igl", grassland = .gs_grassland()),
    .gs_golden_cell_igl_surplus(),
    "cell"
  )
})

testthat::test_that("the split conserves each cell's actual pressure", {
  split <- .gs_split("cell")
  none <- .gs_none("cell")
  both <- dplyr::inner_join(
    dplyr::select(
      split,
      "cell_id",
      "managed_actual_n_t",
      "extensive_actual_n_t"
    ),
    dplyr::select(none, "cell_id", "cell_actual_n_t"),
    by = "cell_id"
  )
  testthat::expect_equal(nrow(both), nrow(none))
  testthat::expect_equal(
    both$managed_actual_n_t + both$extensive_actual_n_t,
    both$cell_actual_n_t
  )
  testthat::expect_equal(sum(both$cell_actual_n_t), 60)
})

testthat::test_that("extensive headroom never nets against managed excess", {
  b <- .gs_cell(.gs_split("cell"), "B")
  # Managed: 15 t against 100 ha x 50 kg/ha = 5 t, an excess of 10.
  # Extensive: 2 t against 200 ha x 30 kg/ha = 6 t, a headroom of 4.
  testthat::expect_equal(b$managed_positive_overshoot_n_t, 10)
  testthat::expect_equal(b$extensive_critical_n_t - b$extensive_actual_n_t, 4)
  testthat::expect_equal(b$extensive_positive_overshoot_n_t, 0)
  testthat::expect_equal(b$cell_positive_overshoot_n_t, 10)
  # Netting would have reported 17 - 11 = 6.
  testthat::expect_equal(b$cell_signed_margin_n_t, 6)
})

testthat::test_that("a demoted cell moves grassland to the extensive side", {
  d <- .gs_cell(.gs_split("cell"), "D")
  none <- .gs_cell(.gs_none("cell"), "D")
  testthat::expect_equal(d$grassland_class, "extensive")
  testthat::expect_equal(d$managed_actual_n_t, 3)
  testthat::expect_equal(d$extensive_actual_n_t, 5)
  # The managed area shrinks by the cell's IMAGE grassland (100 ha).
  testthat::expect_equal(d$managed_area_ha, none$source_area_ha - 100)
  # What remains managed is cropland, at the cell's own ara rate.
  testthat::expect_equal(d$managed_critical_kgn_ha, 70)
  testthat::expect_equal(d$method_allowance_managed, "archive")
  testthat::expect_equal(d$managed_critical_n_t, 70 * 50 / 1000)
  testthat::expect_equal(none$cell_critical_n_t, 40 * 150 / 1000)
  # No archive extensive rate: C's 12 kg/ha, the nearest in country 1.
  testthat::expect_equal(d$extensive_critical_kgn_ha, 12)
  testthat::expect_equal(d$method_allowance_extensive, "nearest_country")
  testthat::expect_equal(d$extensive_critical_n_t, 1.2)
  testthat::expect_equal(d$managed_positive_overshoot_n_t, 0)
  testthat::expect_equal(d$cell_positive_overshoot_n_t, 3.8)
})

testthat::test_that("a promoted extensive-only cell borrows a managed rate", {
  c_cell <- .gs_cell(.gs_split("cell"), "C")
  none <- .gs_cell(.gs_none("cell"), "C")
  testthat::expect_equal(none$coverage_state, "out_of_domain")
  testthat::expect_equal(c_cell$coverage_state, "valid")
  testthat::expect_equal(c_cell$grassland_class, "intensive")
  testthat::expect_equal(c_cell$method_allowance_managed, "nearest_country")
  # A's igl rate: see the fixture header for why B cannot lend and A beats D.
  testthat::expect_equal(c_cell$managed_critical_kgn_ha, 80)
  testthat::expect_equal(c_cell$managed_area_ha, 80)
  testthat::expect_equal(c_cell$managed_critical_n_t, 80 * 80 / 1000)
  testthat::expect_equal(c_cell$cell_positive_overshoot_n_t, 0)
  testthat::expect_equal(c_cell$method_allowance_extensive, "no_area")
})

testthat::test_that("managed rates are only lent by IMAGE-intensive cells", {
  # Take D out of country 1. B, IMAGE-extensive with cropland, is 0.5 degrees
  # from C and has a finite managed (all and ara) rate of 50, but that rate
  # describes cropland; C's promoted grassland needs an igl rate, and the
  # nearest cell with one is A, 1.0 degree away at 80.
  classes <- .gs_classes() |>
    dplyr::mutate(
      country_2010 = dplyr::if_else(
        .data$cell_id == .gs_cell_id("D"),
        3L,
        .data$country_2010
      )
    )
  out <- suppressMessages(
    .gs_run("cell", grassland = .gs_grassland(classes = classes))
  )
  lon <- .gs_lon()
  testthat::expect_lt(
    abs(lon[["B"]] - lon[["C"]]),
    abs(lon[["A"]] - lon[["C"]])
  )
  c_cell <- .gs_cell(out, "C")
  testthat::expect_equal(c_cell$managed_critical_kgn_ha, 80)
  testthat::expect_equal(c_cell$method_allowance_managed, "nearest_country")
  # Every cell with its own archive rate keeps it for its own managed area,
  # whatever its class: B (extensive, with cropland) and D (demoted).
  b <- .gs_cell(out, "B")
  d <- .gs_cell(out, "D")
  testthat::expect_equal(b$managed_critical_kgn_ha, 50)
  testthat::expect_equal(b$method_allowance_managed, "archive")
  testthat::expect_equal(d$managed_critical_kgn_ha, 70)
  testthat::expect_equal(d$method_allowance_managed, "archive")
})

testthat::test_that("WHEP grassland without IMAGE grassland uses WHEP's area", {
  e <- .gs_cell(.gs_split("cell"), "E")
  testthat::expect_equal(e$method_grassland_split, "no_image_grassland")
  testthat::expect_equal(e$extensive_area_ha, 20)
  testthat::expect_equal(
    e$method_allowance_extensive,
    "nearest_country_whep_area"
  )
  testthat::expect_equal(e$extensive_critical_n_t, 12 * 20 / 1000)
  testthat::expect_equal(e$extensive_positive_overshoot_n_t, 1 - 0.24)
  testthat::expect_equal(e$managed_area_ha, 100)
})

testthat::test_that("a cell outside the class table is compared as cropland", {
  g <- .gs_cell(.gs_split("cell"), "G")
  testthat::expect_equal(g$method_grassland_split, "no_grassland")
  testthat::expect_true(is.na(g$grassland_class))
  testthat::expect_equal(g$managed_area_ha, 100)
  testthat::expect_equal(g$extensive_coverage_state, "empty")
  testthat::expect_equal(g$cell_positive_overshoot_n_t, 2)
})

testthat::test_that("pressure on a component with no area is excluded", {
  # F: WHEP books 2 t of crop pressure where IMAGE has no cropland and the
  # cell is extensive. It cannot meet an allowance, so it is left out of the
  # managed comparison and reported -- not charged as 2 t of overshoot.
  testthat::expect_message(
    .gs_run("cell", grassland = .gs_grassland()),
    class = "whep_nbx_zero_land_component"
  )
  testthat::expect_message(
    .gs_run("cell", grassland = .gs_grassland()),
    "managed 2 t N in 1 cell"
  )
  f <- .gs_cell(.gs_split("cell"), "F")
  testthat::expect_equal(f$managed_coverage_state, "zero_land")
  testthat::expect_equal(f$excluded_actual_n_t, 2)
  testthat::expect_true(is.na(f$managed_positive_overshoot_n_t))
  testthat::expect_equal(f$coverage_state, "valid")
  testthat::expect_equal(f$cell_actual_n_t, 1)
  testthat::expect_equal(f$cell_positive_overshoot_n_t, 1 - 0.6)
  grid <- .gs_split("grid")
  f_rows <- dplyr::filter(grid, .data$cell_id == .gs_cell_id("F"))
  testthat::expect_equal(f_rows$item_cbs_code, 3000L)
  # A 3, B 10, C 0, D 3.8, E 0.76, F 0.4, G 2; F's 2 t is not in it.
  testthat::expect_equal(sum(grid$positive_overshoot_n_t), 19.96)
})

testthat::test_that("a component with no rate after transfer is reported", {
  # F loses its own extensive rate and has no country or region donor.
  f_id <- .gs_cell_id("F")
  classes <- .gs_classes() |>
    dplyr::mutate(
      image_region = dplyr::if_else(
        .data$cell_id == f_id,
        NA_integer_,
        .data$image_region
      )
    )
  budget <- .gs_budget() |>
    dplyr::mutate(
      ext_surplus_kgn_ha = dplyr::if_else(
        .data$cell_id == f_id,
        NA_real_,
        .data$ext_surplus_kgn_ha
      )
    )
  grassland <- .gs_grassland(classes, budget)
  # F's crop pressure on zero managed area is reported too, as its own class.
  testthat::expect_message(
    testthat::expect_message(
      .gs_run("cell", grassland = grassland),
      class = "whep_nbx_zero_land_component"
    ),
    class = "whep_nbx_missing_critical_component"
  )
  f <- .gs_cell(suppressMessages(.gs_run("cell", grassland = grassland)), "F")
  testthat::expect_equal(f$extensive_coverage_state, "missing_critical")
  testthat::expect_equal(f$method_allowance_extensive, "none")
  testthat::expect_equal(f$coverage_state, "missing_critical")
  testthat::expect_true(is.na(f$cell_positive_overshoot_n_t))
})

testthat::test_that("crop attribution reconciles per component and cell", {
  cells <- .gs_split("cell") |>
    dplyr::filter(.data$coverage_state == "valid")
  grid <- .gs_split("grid")
  by_cell <- dplyr::summarise(
    grid,
    actual = sum(.data$actual_n_t),
    critical = sum(.data$critical_n_t + .data$unallocated_critical_n_t),
    overshoot = sum(
      .data$positive_overshoot_n_t + .data$unallocated_positive_overshoot_n_t
    ),
    .by = "cell_id"
  ) |>
    dplyr::inner_join(cells, by = "cell_id")
  testthat::expect_equal(nrow(by_cell), nrow(cells))
  testthat::expect_equal(by_cell$actual, by_cell$cell_actual_n_t)
  testthat::expect_equal(by_cell$critical, by_cell$cell_critical_n_t)
  testthat::expect_equal(
    by_cell$overshoot,
    by_cell$cell_positive_overshoot_n_t
  )

  by_component <- grid |>
    dplyr::summarise(
      overshoot = sum(.data$positive_overshoot_n_t),
      target = dplyr::if_else(
        dplyr::first(.data$boundary_component) == "managed",
        dplyr::first(.data$managed_positive_overshoot_n_t),
        dplyr::first(.data$extensive_positive_overshoot_n_t)
      ),
      .by = c("cell_id", "boundary_component")
    )
  testthat::expect_equal(by_component$overshoot, by_component$target)
  a <- dplyr::filter(grid, .data$cell_id == .gs_cell_id("A"))
  testthat::expect_equal(a$pressure_share, c(8, 1, 3) / 12)

  country <- .gs_split("country")
  testthat::expect_equal(sum(country$actual_n_t), sum(cells$cell_actual_n_t))
  testthat::expect_equal(
    sum(country$positive_overshoot_n_t) +
      sum(country$unallocated_positive_overshoot_n_t),
    sum(cells$cell_positive_overshoot_n_t)
  )
  area_2 <- dplyr::filter(country, .data$area_code == 2L)
  testthat::expect_equal(sort(area_2$item_cbs_code), c(2513L, 3000L))
  testthat::expect_equal(area_2$actual_n_t, c(1, 1))
})

testthat::test_that("the component check catches what the cell check cannot", {
  # One cell, one managed and one extensive row. 0.5 t of allowance has moved
  # from the extensive row to the managed row: the cell still sums to 2 t, so
  # only the per-component identity can see it.
  moved <- tibble::tibble(
    cell_id = 1L,
    year = 2015L,
    boundary_component = c("managed", "extensive"),
    actual_n_t = c(1, 1),
    critical_n_t = c(1.5, 0.5),
    signed_margin_n_t = c(-0.5, 0.5),
    positive_overshoot_n_t = c(0, 0),
    unallocated_critical_n_t = 0,
    unallocated_signed_margin_n_t = 0,
    unallocated_positive_overshoot_n_t = 0,
    cell_actual_n_t = 2,
    cell_critical_n_t = 2,
    cell_signed_margin_n_t = 0,
    cell_positive_overshoot_n_t = 0,
    unit_actual_n_t = 1,
    unit_critical_n_t = 1,
    unit_signed_margin_n_t = 0,
    unit_positive_overshoot_n_t = 0
  )
  testthat::expect_no_error(
    whep:::.nbx_assert_reconciled_by(
      moved,
      c("cell_id", "year"),
      "cell",
      1e-10
    )
  )
  testthat::expect_error(
    whep:::.nbx_assert_reconciliation(moved),
    class = "whep_nbx_reconciliation"
  )
})

testthat::test_that("metric = 'input' uses the extensive input budget", {
  out <- .gs_split("cell", metric = "input")
  b <- .gs_cell(out, "B")
  d <- .gs_cell(out, "D")
  testthat::expect_equal(b$extensive_critical_kgn_ha, 45)
  testthat::expect_equal(b$extensive_critical_n_t, 45 * 200 / 1000)
  # D borrows C's input rate, 20 kg/ha.
  testthat::expect_equal(d$extensive_critical_n_t, 20 * 100 / 1000)
})

testthat::test_that("the class of the actual year is used", {
  out <- suppressMessages(whep::build_n_boundary_exceedance(
    surplus = .gs_surplus(2010L),
    critical = .gs_critical(),
    land_use = "all",
    resolution = "cell",
    actual_year = 2010L,
    critical_reference_year = 2010L,
    grassland = .gs_grassland()
  ))
  d <- .gs_cell(out, "D")
  testthat::expect_equal(d$grassland_class, "intensive")
  testthat::expect_equal(d$extensive_actual_n_t, 0)
  # 2010 is the IMAGE map: D's managed area is the deposited source area,
  # and its ara + igl allowance is the all-scope one, (70*50 + 25*100)/1000.
  testthat::expect_equal(d$managed_area_ha, 150)
  testthat::expect_equal(d$managed_critical_n_t, 6)
  none <- whep::build_n_boundary_exceedance(
    surplus = .gs_surplus(2010L),
    critical = .gs_critical(),
    land_use = "all",
    resolution = "cell",
    actual_year = 2010L,
    critical_reference_year = 2010L,
    grassland_split = "none"
  )
  both <- dplyr::inner_join(
    dplyr::select(out, "cell_id", "managed_critical_n_t"),
    dplyr::select(none, "cell_id", "cell_critical_n_t"),
    by = "cell_id"
  ) |>
    dplyr::filter(!is.na(.data$cell_critical_n_t))
  testthat::expect_equal(both$managed_critical_n_t, both$cell_critical_n_t)
})

testthat::test_that("ara plus igl reproduces the all-scope allowance", {
  # 10 ha of cropland at ara 50 plus 5 ha of intensive grassland at igl 80 is
  # 0.5 + 0.4 = 0.9 t; the all-scope rate, 60 over 15 ha, is also 0.9 t.
  a_id <- .gs_cell_id("A")
  surplus <- dplyr::filter(.gs_surplus(2010L), .data$lon == 0.25)
  critical <- .gs_critical() |>
    dplyr::filter(.data$lon == 0.25) |>
    dplyr::mutate(source_area_ha = 15)
  classes <- .gs_classes() |>
    dplyr::filter(.data$cell_id == a_id) |>
    dplyr::mutate(a_crop_ha = 10, grass_ha_image = 5, whep_grass_ha = 5)
  grassland <- .gs_grassland(classes = classes)
  grassland$critical_ara <- dplyr::filter(
    grassland$critical_ara,
    .data$lon == 0.25
  )
  grassland$critical_igl <- dplyr::filter(
    grassland$critical_igl,
    .data$lon == 0.25
  )
  run <- \(split) {
    whep::build_n_boundary_exceedance(
      surplus = surplus,
      critical = critical,
      land_use = "all",
      resolution = "cell",
      actual_year = 2010L,
      critical_reference_year = 2010L,
      grassland_split = split,
      grassland = grassland
    )
  }
  split <- run("image_density")
  testthat::expect_equal(split$managed_critical_n_t, 0.9)
  testthat::expect_equal(split$managed_critical_kgn_ha, 60)
  testthat::expect_equal(run("none")$cell_critical_n_t, 0.9)
})

testthat::test_that("the split never falls back when its inputs are absent", {
  testthat::expect_error(
    .gs_run("cell"),
    class = "whep_nbx_grassland_missing"
  )
  testthat::expect_error(
    .gs_run("cell", grassland = list(classes = .gs_classes())),
    class = "whep_nbx_grassland_missing"
  )
  testthat::expect_error(
    .gs_run("cell", grassland = list(extensive_budget = .gs_budget())),
    class = "whep_nbx_grassland_missing"
  )
  no_igl <- .gs_grassland()
  no_igl$critical_igl <- NULL
  testthat::expect_error(
    .gs_run("cell", grassland = no_igl),
    class = "whep_nbx_grassland_missing"
  )
  testthat::expect_error(
    .gs_run("cell", metric = "new_fixation", grassland = .gs_grassland()),
    class = "whep_nbx_grassland_metric"
  )
})

testthat::test_that("the ara and igl layers must match the compared surface", {
  swapped <- .gs_grassland()
  swapped$critical_ara <- .gs_layer("igl")
  testthat::expect_error(
    .gs_run("cell", grassland = swapped),
    class = "whep_nbx_grassland_bad_layer"
  )
  other_threshold <- .gs_grassland()
  other_threshold$critical_igl$critical_threshold <- "de"
  testthat::expect_error(
    .gs_run("cell", grassland = other_threshold),
    class = "whep_nbx_grassland_bad_layer"
  )
  # Surplus layers against an input comparison.
  testthat::expect_error(
    .gs_run("cell", metric = "input", grassland = .gs_grassland()),
    class = "whep_nbx_grassland_bad_layer"
  )
})

testthat::test_that("the split refuses inputs it cannot interpret", {
  # Grassland pressure in a cell the class table does not carry.
  no_e <- dplyr::filter(.gs_classes(), .data$cell_id != .gs_cell_id("E"))
  testthat::expect_error(
    .gs_run("cell", grassland = .gs_grassland(classes = no_e)),
    class = "whep_nbx_grassland_uncovered"
  )
  # A class table built from another map than the critical surface.
  shifted <- dplyr::mutate(.gs_classes(), a_crop_ha = .data$a_crop_ha + 1)
  testthat::expect_error(
    .gs_run("cell", grassland = .gs_grassland(classes = shifted)),
    class = "whep_nbx_grassland_area_mismatch"
  )
  bad_class <- dplyr::mutate(.gs_classes(), grassland_class = "pastoral")
  testthat::expect_error(
    .gs_run("cell", grassland = .gs_grassland(classes = bad_class)),
    class = "whep_nbx_grassland_bad_classes"
  )
  testthat::expect_error(
    .gs_run("cell", grassland = .gs_grassland(classes = .gs_classes(2020L))),
    class = "whep_nbx_grassland_uncovered"
  )
})

testthat::test_that("zero-area grassland in an unclassified cell is managed", {
  # A grassland row with no area but non-zero pressure in G, which the class
  # table does not carry: soil mineralisation the balance books where no
  # grassland map has grassland (2010 real data: 1086 cells, 2.5 kt N input,
  # all of it from soil organic matter). It joins the managed component, as
  # it joins the cell in the unsplit comparison.
  surplus <- dplyr::bind_rows(
    .gs_surplus(),
    tibble::tibble(
      area_code = 1L,
      item_cbs_code = 3000L,
      area_ha = 0,
      surplus_n_t = 2,
      lon = .gs_lon()[["G"]],
      lat = 0.25,
      year = 2015L,
      n_input_std_t = 2
    )
  )
  run <- \(surplus, ...) {
    suppressMessages(whep::build_n_boundary_exceedance(
      surplus = surplus,
      critical = .gs_critical(),
      land_use = "all",
      resolution = "cell",
      actual_year = 2015L,
      critical_reference_year = 2010L,
      ...
    ))
  }
  split <- .gs_cell(run(surplus, grassland = .gs_grassland()), "G")
  none <- .gs_cell(run(surplus, grassland_split = "none"), "G")
  # Managed: 9 t cropland + 2 t zero-area grassland against 70 kg/ha on its
  # 100 ha of cropland (7 t), so 4 t overshoot, as without the split.
  testthat::expect_equal(split$managed_actual_n_t, 11)
  testthat::expect_equal(split$managed_critical_n_t, 7)
  testthat::expect_equal(split$extensive_actual_n_t, 0)
  testthat::expect_equal(split$cell_positive_overshoot_n_t, 4)
  testthat::expect_equal(
    split$cell_positive_overshoot_n_t,
    none$cell_positive_overshoot_n_t
  )
  # The same row with area is grassland the class table misses: still refused.
  surplus$area_ha[nrow(surplus)] <- 5
  testthat::expect_error(
    run(surplus, grassland = .gs_grassland()),
    class = "whep_nbx_grassland_uncovered"
  )
})

testthat::test_that("an all-missing extensive budget is an absent input", {
  vacuous <- dplyr::mutate(.gs_budget(), ext_surplus_kgn_ha = NA_real_)
  expect_supplied_guard(
    identity = all(is.na(vacuous$ext_surplus_kgn_ha)) &&
      nrow(vacuous) == nrow(.gs_budget()),
    guard = .gs_run("cell", grassland = .gs_grassland(budget = vacuous))
  )
})

# A compared component with allowance area and no pressure row still owns its
# allowance: an IMAGE-extensive cell with no WHEP grassland that year, or IMAGE
# cropland where WHEP books only grassland. Every crop-level grain must carry
# that allowance, so the totals there equal the cell totals.
.gs_expect_rowless_carried <- function(surplus, component) {
  run <- \(resolution) {
    suppressMessages(whep::build_n_boundary_exceedance(
      surplus = surplus,
      critical = .gs_critical(),
      land_use = "all",
      resolution = resolution,
      actual_year = 2015L,
      critical_reference_year = 2010L,
      grassland = .gs_grassland()
    ))
  }
  cells <- dplyr::filter(run("cell"), .data$coverage_state == "valid")
  b <- .gs_cell(cells, "B")
  testthat::expect_equal(b[[paste0(component, "_actual_n_t")]], 0)
  testthat::expect_gt(b[[paste0(component, "_critical_n_t")]], 0)
  # Each resolution is built once; the grid result is read again below.
  outs <- purrr::map(
    rlang::set_names(c("grid", "country", "image_region")),
    run
  )
  purrr::iwalk(outs, \(out, resolution) {
    testthat::expect_equal(
      sum(out$actual_n_t),
      sum(cells$cell_actual_n_t),
      label = paste(resolution, "actual")
    )
    testthat::expect_equal(
      sum(out$critical_n_t) + sum(out$unallocated_critical_n_t),
      sum(cells$cell_critical_n_t),
      label = paste(resolution, "critical")
    )
    testthat::expect_equal(
      sum(out$signed_margin_n_t) + sum(out$unallocated_signed_margin_n_t),
      sum(cells$cell_signed_margin_n_t),
      label = paste(resolution, "margin")
    )
    testthat::expect_equal(
      sum(out$positive_overshoot_n_t) +
        sum(out$unallocated_positive_overshoot_n_t),
      sum(cells$cell_positive_overshoot_n_t),
      label = paste(resolution, "overshoot")
    )
  })
  grid <- outs$grid
  residual <- dplyr::filter(
    grid,
    .data$cell_id == .gs_cell_id("B"),
    .data$attribution_record_type == "cell_residual"
  )
  testthat::expect_equal(residual$boundary_component, component)
  testthat::expect_equal(
    residual$unallocated_critical_n_t,
    b[[paste0(component, "_critical_n_t")]]
  )
  testthat::expect_equal(
    residual$unallocated_signed_margin_n_t,
    -b[[paste0(component, "_critical_n_t")]]
  )
  testthat::expect_equal(residual$unallocated_positive_overshoot_n_t, 0)
}

testthat::test_that("a row-less extensive component keeps its allowance", {
  no_grass <- dplyr::filter(
    .gs_surplus(),
    !(.data$lon == 0.75 & .data$item_cbs_code == 3000L)
  )
  .gs_expect_rowless_carried(no_grass, "extensive")
})

testthat::test_that("a row-less managed component keeps its allowance", {
  no_crop <- dplyr::filter(
    .gs_surplus(),
    !(.data$lon == 0.75 & .data$item_cbs_code == 2511L)
  )
  .gs_expect_rowless_carried(no_crop, "managed")
})

# IMAGE-intensive grassland with no published igl value (435 cells in the
# archive) is not lent a rate: its grassland part stays uncompared, as in the
# published surface, and its cropland is still compared at its own ara rate
# (maintainer decision 2026-09-24). Only grassland promoted from extensive
# borrows an igl rate.
.gs_without_igl <- function(cells) {
  grassland <- .gs_grassland()
  grassland$critical_igl <- dplyr::filter(
    grassland$critical_igl,
    !.data$lon %in% .gs_lon()[cells]
  )
  grassland
}

testthat::test_that("IMAGE-intensive grassland without igl is not compared", {
  grassland <- .gs_without_igl("A")
  run <- \(resolution) .gs_run(resolution, grassland = grassland)
  testthat::expect_message(
    testthat::expect_message(
      run("cell"),
      class = "whep_nbx_zero_land_component"
    ),
    class = "whep_nbx_missing_critical_component"
  )
  testthat::expect_message(
    suppressMessages(run("cell"), classes = "whep_nbx_zero_land_component"),
    "managed 3 t N in 1 cell"
  )
  cells <- suppressMessages(run("cell"))
  a <- .gs_cell(cells, "A")
  # A's 3 t of intensive grassland pressure leaves the comparison; its
  # cropland (100 ha at ara 50 = 5 t) meets its 9 t of crop pressure.
  testthat::expect_equal(a$method_allowance_managed, "none")
  testthat::expect_equal(a$coverage_state, "valid")
  testthat::expect_equal(a$managed_area_ha, 100)
  testthat::expect_equal(a$managed_critical_n_t, 5)
  testthat::expect_equal(a$managed_actual_n_t, 9)
  testthat::expect_equal(a$managed_positive_overshoot_n_t, 4)
  testthat::expect_equal(a$excluded_igl_actual_n_t, 3)
  testthat::expect_equal(a$excluded_actual_n_t, 3)
  testthat::expect_equal(
    a$managed_actual_n_t + a$extensive_actual_n_t + a$excluded_igl_actual_n_t,
    12
  )
  # A no longer lends; C, promoted, borrows D's igl rate instead.
  c_cell <- .gs_cell(cells, "C")
  testthat::expect_equal(c_cell$managed_critical_kgn_ha, 25)
  testthat::expect_equal(c_cell$method_allowance_managed, "nearest_country")
  grid <- suppressMessages(run("grid"))
  a_rows <- dplyr::filter(grid, .data$cell_id == .gs_cell_id("A"))
  testthat::expect_setequal(a_rows$item_cbs_code, c(2511L, 2513L))
  testthat::expect_equal(sum(a_rows$critical_n_t), 5)
})

testthat::test_that("an intensive-only cell without igl stays uncompared", {
  # The published surface has no value for A: no igl, and no cropland.
  a_lon <- .gs_lon()[["A"]]
  grassland <- .gs_without_igl("A")
  grassland$classes <- dplyr::mutate(
    grassland$classes,
    a_crop_ha = dplyr::if_else(.data$lon == a_lon, 0, .data$a_crop_ha)
  )
  grassland$critical_ara <- dplyr::filter(
    grassland$critical_ara,
    .data$lon != a_lon
  )
  surplus <- dplyr::filter(
    .gs_surplus(),
    .data$lon != a_lon | .data$item_cbs_code == 3000L
  )
  out <- suppressMessages(whep::build_n_boundary_exceedance(
    surplus = surplus,
    critical = dplyr::filter(.gs_critical(), .data$lon != a_lon),
    land_use = "all",
    resolution = "cell",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland = grassland
  ))
  a <- .gs_cell(out, "A")
  testthat::expect_equal(a$coverage_state, "missing_critical")
  testthat::expect_equal(a$method_allowance_managed, "none")
  testthat::expect_equal(a$excluded_igl_actual_n_t, 3)
  testthat::expect_true(is.na(a$cell_positive_overshoot_n_t))
})

testthat::test_that("a pressure-only cell outside the domain has no method", {
  stray <- tibble::tibble(
    lon = 7.25,
    lat = 0.25,
    area_code = 1L,
    item_cbs_code = 2511L,
    area_ha = 10,
    surplus_n_t = 1,
    year = 2015L,
    n_input_std_t = 1
  )
  out <- suppressMessages(whep::build_n_boundary_exceedance(
    surplus = dplyr::bind_rows(.gs_surplus(), stray),
    critical = .gs_critical(),
    land_use = "all",
    resolution = "cell",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland = .gs_grassland()
  ))
  cell <- dplyr::filter(out, .data$lon == 7.25)
  testthat::expect_equal(cell$coverage_state, "out_of_domain")
  testthat::expect_true(is.na(cell$method_allowance_managed))
  testthat::expect_true(is.na(cell$method_allowance_extensive))
  testthat::expect_true(is.na(cell$managed_coverage_state))
})

testthat::test_that("an all-missing ara layer is an absent input", {
  grassland <- .gs_grassland()
  grassland$critical_ara$value <- NA_real_
  expect_supplied_guard(
    identity = nrow(grassland$critical_ara) == 5L &&
      all(grassland$critical_ara$critical_land_use == "ara"),
    guard = .gs_run("cell", grassland = grassland)
  )
})

testthat::test_that("an all-zero igl layer is an absent input", {
  grassland <- .gs_grassland()
  grassland$critical_igl$value <- 0
  expect_supplied_guard(
    identity = nrow(grassland$critical_igl) == 2L &&
      all(grassland$critical_igl$critical_land_use == "igl"),
    guard = .gs_run("cell", grassland = grassland)
  )
})

testthat::test_that("ara and igl must be the 2010 reference layers", {
  grassland <- .gs_grassland()
  grassland$critical_igl$critical_year <- 2011L
  testthat::expect_error(
    .gs_run("cell", grassland = grassland),
    class = "whep_nbx_grassland_bad_layer"
  )
})

testthat::test_that("ara and igl must combine into the all surface", {
  # A: all is 60; with igl 90 instead of 80, (50*100 + 90*50)/150 = 63.3,
  # 5.6 % off. D and the single-use cells still agree.
  grassland <- .gs_grassland()
  grassland$critical_igl <- dplyr::mutate(
    grassland$critical_igl,
    value = dplyr::if_else(.data$lon == .gs_lon()[["A"]], 90, .data$value)
  )
  testthat::expect_error(
    .gs_run("cell", grassland = grassland),
    class = "whep_nbx_grassland_bad_layer"
  )
  testthat::expect_error(
    .gs_run("cell", grassland = grassland),
    "1 cell.*cell 129241"
  )
  # Within 1 % passes: igl 81 gives 60.33, 0.56 % off.
  grassland$critical_igl$value[[1L]] <- 81
  testthat::expect_no_error(
    suppressMessages(.gs_run("cell", grassland = grassland))
  )
})

# ---- negative_critical x grassland_split (#1290 x #1316) -------------------

# Cell A: ara -60 on 100 ha of cropland, igl +30 on 50 ha of intensive
#   grassland, so the managed allowance is (-6000 + 1500) / 1000 = -4.5 t and
#   the all-scope rate is -4500 / 150 = -30 kg/ha.
# Cell D: ara -20 on 50 ha, igl +40 on 100 ha, so all = 3000 / 150 = 20
#   kg/ha, positive. In 2015 D's grassland is demoted to extensive, so its
#   managed allowance is its cropland alone: -20 * 50 / 1000 = -1 t.
.gs_negative_grassland <- function() {
  grassland <- .gs_grassland()
  a_d <- c(.gs_lon()[["A"]], .gs_lon()[["D"]])
  grassland$critical_ara <- dplyr::mutate(
    grassland$critical_ara,
    value = dplyr::case_when(
      .data$lon == a_d[[1]] ~ -60,
      .data$lon == a_d[[2]] ~ -20,
      .default = .data$value
    )
  )
  grassland$critical_igl <- dplyr::mutate(
    grassland$critical_igl,
    value = dplyr::if_else(.data$lon == a_d[[1]], 30, 40)
  )
  grassland
}

.gs_negative_critical <- function() {
  a_d <- c(.gs_lon()[["A"]], .gs_lon()[["D"]])
  dplyr::mutate(
    .gs_critical(),
    critical_kgn_ha = dplyr::case_when(
      .data$lon == a_d[[1]] ~ -30,
      .data$lon == a_d[[2]] ~ 20,
      .default = .data$critical_kgn_ha
    )
  )
}

.gs_negative_run <- function(
  negative_critical,
  resolution = "cell",
  year = 2015L,
  ...
) {
  whep::build_n_boundary_exceedance(
    surplus = .gs_surplus(year),
    critical = .gs_negative_critical(),
    land_use = "all",
    resolution = resolution,
    actual_year = year,
    critical_reference_year = 2010L,
    negative_critical = negative_critical,
    ...
  )
}

testthat::test_that("the clamp acts on each split component's allowance", {
  grassland <- .gs_negative_grassland()
  keep <- suppressMessages(.gs_negative_run("keep", grassland = grassland))
  clamp <- suppressMessages(.gs_negative_run("clamp", grassland = grassland))
  pick <- \(out, cell) dplyr::filter(out, .data$cell_id == .gs_cell_id(cell))

  # A: managed pressure 8 + 1 crops + 3 intensive grass = 12 t.
  testthat::expect_equal(pick(keep, "A")$managed_critical_n_t, -4.5)
  testthat::expect_equal(pick(keep, "A")$managed_positive_overshoot_n_t, 16.5)
  testthat::expect_equal(pick(clamp, "A")$managed_critical_n_t, 0)
  testthat::expect_equal(pick(clamp, "A")$managed_positive_overshoot_n_t, 12)
  # The component total is clamped, not the ara and igl rates one by one
  # (that would leave 30 * 50 / 1000 = 1.5 t).
  testthat::expect_equal(pick(clamp, "A")$managed_critical_kgn_ha, 0)
  testthat::expect_equal(pick(clamp, "A")$source_managed_critical_kgn_ha, -30)
  testthat::expect_equal(pick(keep, "A")$managed_critical_kgn_ha, -30)
  testthat::expect_equal(pick(clamp, "A")$source_critical_kgn_ha, -30)
  testthat::expect_equal(pick(clamp, "A")$critical_kgn_ha, 0)

  # D: the all-scope rate (20) is positive, but the managed component that is
  # compared (cropland only after demotion) is -1 t; the clamp reaches it.
  testthat::expect_equal(pick(clamp, "D")$critical_kgn_ha, 20)
  testthat::expect_equal(pick(keep, "D")$managed_critical_n_t, -1)
  testthat::expect_equal(pick(keep, "D")$managed_positive_overshoot_n_t, 4)
  testthat::expect_equal(pick(clamp, "D")$managed_critical_n_t, 0)
  testthat::expect_equal(pick(clamp, "D")$managed_positive_overshoot_n_t, 3)
  # Its extensive component (C's borrowed 12 kg/ha on 100 ha) is untouched.
  testthat::expect_equal(
    pick(clamp, "D")$extensive_critical_n_t,
    pick(keep, "D")$extensive_critical_n_t
  )
  testthat::expect_equal(pick(clamp, "D")$extensive_critical_n_t, 1.2)
  testthat::expect_equal(
    clamp$extensive_critical_kgn_ha,
    clamp$source_extensive_critical_kgn_ha
  )
  # The cell overshoot is still the unnetted sum of the component overshoots.
  testthat::expect_equal(
    pick(clamp, "D")$cell_positive_overshoot_n_t,
    3 + pick(clamp, "D")$extensive_positive_overshoot_n_t
  )

  # Cells with no negative allowance are identical under both settings.
  others <- \(out) {
    out |>
      dplyr::filter(!.data$cell_id %in% .gs_cell_id(c("A", "D"))) |>
      dplyr::select(-"negative_critical")
  }
  testthat::expect_equal(others(clamp), others(keep))
  testthat::expect_true(all(clamp$negative_critical == "clamp"))
  testthat::expect_true(all(keep$grassland_split == "image_density"))
})

testthat::test_that("the clamped split matches the unsplit clamp in 2010", {
  # With the 2010 classes every managed component is the all-scope land, so
  # clamping the component equals clamping the all-scope rate.
  grassland <- .gs_negative_grassland()
  split <- suppressMessages(.gs_negative_run(
    "clamp",
    year = 2010L,
    grassland = grassland
  ))
  none <- suppressMessages(.gs_negative_run(
    "clamp",
    year = 2010L,
    grassland_split = "none"
  ))
  both <- dplyr::inner_join(
    dplyr::select(split, "cell_id", "managed_critical_n_t"),
    dplyr::select(none, "cell_id", "cell_critical_n_t"),
    by = "cell_id"
  ) |>
    dplyr::filter(!is.na(.data$cell_critical_n_t))
  testthat::expect_equal(both$managed_critical_n_t, both$cell_critical_n_t)
  testthat::expect_equal(
    both$managed_critical_n_t[both$cell_id == .gs_cell_id("A")],
    0
  )
})

testthat::test_that("the clamped split keeps within-boundary mass per unit", {
  grassland <- .gs_negative_grassland()
  grid <- suppressMessages(.gs_negative_run(
    "clamp",
    resolution = "grid",
    grassland = grassland
  ))
  a_managed <- dplyr::filter(
    grid,
    .data$cell_id == .gs_cell_id("A"),
    .data$boundary_component == "managed"
  )
  # min(actual 12, clamped allowance 0) = 0; under "keep" it would be -4.5.
  testthat::expect_equal(sum(a_managed$within_boundary_n_t), 0)
  testthat::expect_equal(sum(a_managed$exceedance_n_t), 12)
})

testthat::test_that("binding labels only the managed rows under the split", {
  critical <- .gs_critical()
  binding <- tibble::tibble(
    cell_id = .gs_cell_id(c("A", "B", "D", "E", "G")),
    binding_threshold = "groundwater",
    binding_matches_mi = TRUE,
    critical_mi_kgn_ha = critical$critical_kgn_ha,
    critical_land_use = "all"
  )
  grid <- suppressMessages(.gs_run(
    "grid",
    grassland = .gs_grassland(),
    binding = binding
  ))
  managed <- dplyr::filter(grid, .data$boundary_component == "managed")
  extensive <- dplyr::filter(grid, .data$boundary_component == "extensive")
  testthat::expect_gt(nrow(extensive), 0)
  testthat::expect_true(all(is.na(extensive$binding_threshold)))
  testthat::expect_true(all(is.na(extensive$binding_matches_mi)))
  labelled <- dplyr::filter(managed, .data$cell_id %in% binding$cell_id)
  testthat::expect_true(all(labelled$binding_threshold == "groundwater"))
  cells <- suppressMessages(.gs_run(
    "cell",
    grassland = .gs_grassland(),
    binding = binding
  ))
  testthat::expect_equal(
    cells$binding_threshold[cells$cell_id %in% binding$cell_id],
    rep("groundwater", 5L)
  )
})

testthat::test_that("rainfed and irrigated rows are summed before the exceedance", {
  x <- tibble::tribble(
    ~cell_id, ~source_row, ~source_col, ~lon, ~lat, ~polity_code,
    ~item_cbs_code, ~year, ~area_ha, ~actual_n_t, ~water_regime,
    1L, 1L, 1L, 0.25, 0.25, "ARM-1991-2025", 2511L, 2010L, 70, -2, "rainfed",
    1L, 1L, 1L, 0.25, 0.25, "ARM-1991-2025", 2511L, 2010L, 30, 5, "irrigated",
    2L, 1L, 2L, 0.75, 0.25, "ARM-1991-2025", 2511L, 2010L, NA, NA, "rainfed",
    2L, 1L, 2L, 0.75, 0.25, "ARM-1991-2025", 2511L, 2010L, NA, NA, "irrigated"
  )
  out <- whep:::.nbx_collapse_regimes(x)
  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_false(rlang::has_name(out, "water_regime"))
  testthat::expect_equal(out$actual_n_t, c(3, NA))
  testthat::expect_equal(out$area_ha, c(100, NA))
  unsplit <- dplyr::select(x[1, ], -"water_regime")
  testthat::expect_identical(whep:::.nbx_collapse_regimes(unsplit), unsplit)
})

testthat::test_that("the shared split fixtures were never mutated", {
  .gs_split("cell")
  .gs_none("cell")
  expect_n_fixtures_unchanged("nbx_")
})

testthat::test_that("a recomputed allowance is stamped apart from the deposit", {
  archive <- .nbx_run(c(4, 4))
  testthat::expect_true(all(archive$method_boundary == "schulte_uebbing_grid"))
  boundary <- .nbx_boundary()
  boundary$method_critical_n <- "reproduced"
  reproduced <- .nbx_run(c(4, 4), boundary = boundary)
  testthat::expect_true(all(
    reproduced$method_boundary == "schulte_uebbing_grid_reproduced"
  ))
  # Same numbers: only the provenance differs.
  testthat::expect_equal(
    reproduced$exceedance_n_t,
    archive$exceedance_n_t
  )
})

testthat::test_that("grassland-split layers must share the critical method", {
  critical <- tibble::tibble(method_critical_n = "reproduced")
  grassland <- list(
    critical_ara = tibble::tibble(method_critical_n = "reproduced"),
    critical_igl = tibble::tibble(method_critical_n = "archive")
  )
  testthat::expect_error(
    whep:::.nbx_critical_method(critical, grassland, split = TRUE),
    class = "whep_nbx_mixed_critical_method"
  )
  # Without the split the grassland layers are not compared, and a layer
  # that predates the stamp counts as the deposit.
  testthat::expect_equal(
    whep:::.nbx_critical_method(critical, grassland, split = FALSE),
    "reproduced"
  )
  testthat::expect_equal(
    whep:::.nbx_critical_method(tibble::tibble(x = 1), list(), FALSE),
    "archive"
  )
})

testthat::test_that("build_n_boundary_exceedance drops legacy alias arguments", {
  fmls <- names(formals(whep::build_n_boundary_exceedance))
  testthat::expect_false(any(
    c("actual", "boundary", "indicator", "land_class", "cell_polity") %in% fmls
  ))
})

testthat::test_that("build_n_boundary_exceedance runs on pure polity_code with parity", {
  code_map <- c("1" = "ARM-1991-2025", "2" = "AFG-1919-2025")
  surplus_area <- .nbx_actual(c(4, 4), year = 2015L)
  surplus_pol <- surplus_area |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
  testthat::expect_false("area_code" %in% names(surplus_pol))

  for (res in c("cell", "grid", "country")) {
    out_area <- whep::build_n_boundary_exceedance(
      surplus = surplus_area,
      critical = .nbx_boundary(),
      land_use = "ara",
      resolution = res,
      actual_year = 2015L,
      critical_reference_year = 2010L
    )
    out_pol <- whep::build_n_boundary_exceedance(
      surplus = surplus_pol,
      critical = .nbx_boundary(),
      land_use = "ara",
      resolution = res,
      actual_year = 2015L,
      critical_reference_year = 2010L
    )
    testthat::expect_false("area_code" %in% names(out_pol))
    if (res != "cell") {
      testthat::expect_true("polity_code" %in% names(out_pol))
      testthat::expect_equal(out_pol$exceedance_n_t, out_area$exceedance_n_t)
      testthat::expect_equal(
        out_pol$within_boundary_n_t,
        out_area$within_boundary_n_t
      )
    } else {
      testthat::expect_equal(
        out_pol$cell_positive_overshoot_n_t,
        out_area$cell_positive_overshoot_n_t
      )
    }
  }
})

testthat::test_that("vectorised nbx helpers handle NA, NaN, zero rows, and multi-method collapse", {
  # 1. .nbx_collapse_regimes: mixed NA + known, all-NA, and zero-row inputs
  reg_tbl <- tibble::tribble(
    ~cell_id, ~source_row, ~source_col, ~lon, ~lat, ~polity_code,
    ~item_cbs_code, ~year, ~water_regime, ~area_ha, ~actual_n_t,
    ~production_n_t,
    129961L,  180L,        361L,        0.25, 0.25, "ARM-1991-2025",
    2511L,          2015L, "rainfed",     60,       10,          NA_real_,
    129961L,  180L,        361L,        0.25, 0.25, "ARM-1991-2025",
    2511L,          2015L, "irrigated",   40,       NA_real_,    NA_real_,
    129962L,  180L,        362L,        0.75, 0.25, "ARM-1991-2025",
    2511L,          2015L, "rainfed",     30,       5,           2,
    129962L,  180L,        362L,        0.75, 0.25, "ARM-1991-2025",
    2511L,          2015L, "irrigated",   20,       3,           4
  )
  col_out <- whep:::.nbx_collapse_regimes(reg_tbl)
  testthat::expect_identical(nrow(col_out), 2L)
  testthat::expect_equal(col_out$area_ha, c(100, 50))
  testthat::expect_equal(col_out$actual_n_t, c(10, 8))
  testthat::expect_true(is.na(col_out$production_n_t[[1L]]))
  testthat::expect_equal(col_out$production_n_t[[2L]], 6)

  col_empty <- whep:::.nbx_collapse_regimes(reg_tbl[0L, ])
  testthat::expect_identical(nrow(col_empty), 0L)
  testthat::expect_false("water_regime" %in% names(col_empty))

  # 2. .nbx_build_cells normalizes NaN to NA_real_ and handles empty actual
  nan_actual <- .nbx_actual(c(NaN, 2), year = 2015L)
  nan_out <- whep::build_n_boundary_exceedance(
    surplus = nan_actual,
    critical = .nbx_boundary(),
    land_use = "ara",
    resolution = "cell",
    actual_year = 2015L,
    critical_reference_year = 2010L
  )
  testthat::expect_true(is.na(nan_out$cell_actual_n_t))
  testthat::expect_false(is.nan(nan_out$cell_actual_n_t))
  testthat::expect_identical(nan_out$coverage_state, "missing_actual")

  # 3. .nbx_assert_reconciled_by zero-row safe and aborts on breach
  empty_rec <- tibble::tibble(
    cell_id = integer(),
    year = integer(),
    actual_n_t = double(),
    critical_n_t = double(),
    signed_margin_n_t = double(),
    positive_overshoot_n_t = double(),
    unallocated_critical_n_t = double(),
    unallocated_signed_margin_n_t = double(),
    unallocated_positive_overshoot_n_t = double(),
    cell_actual_n_t = double(),
    cell_critical_n_t = double(),
    cell_signed_margin_n_t = double(),
    cell_positive_overshoot_n_t = double()
  )
  testthat::expect_identical(
    whep:::.nbx_assert_reconciled_by(
      empty_rec,
      c("cell_id", "year"),
      "cell",
      1e-10
    ),
    empty_rec
  )
  bad_rec <- tibble::tibble(
    cell_id = 1L,
    year = 2015L,
    actual_n_t = 10,
    critical_n_t = 5,
    signed_margin_n_t = 5,
    positive_overshoot_n_t = 5,
    unallocated_critical_n_t = 0,
    unallocated_signed_margin_n_t = 0,
    unallocated_positive_overshoot_n_t = 0,
    cell_actual_n_t = 99,
    cell_critical_n_t = 5,
    cell_signed_margin_n_t = 5,
    cell_positive_overshoot_n_t = 5
  )
  testthat::expect_error(
    whep:::.nbx_assert_reconciled_by(
      bad_rec,
      c("cell_id", "year"),
      "cell",
      1e-10
    ),
    class = "whep_nbx_reconciliation"
  )

  # 4. .nbx_aggregate collapses distinct method_grassland_split in sorted order
  out_pol <- .gs_run("polity", grassland = .gs_grassland())
  # Polity 1 spans cells A, B, C, D, E, G: image2010_density_rank, no_grassland, no_image_grassland
  p1_wheat <- out_pol[
    out_pol$area_code == 1L & out_pol$item_cbs_code == 2511L,
  ]
  testthat::expect_identical(
    p1_wheat$method_grassland_split,
    "image2010_density_rank;no_grassland;no_image_grassland"
  )
})

testthat::test_that("build_n_boundary_exceedance derives surplus_n_t from surplus_kgn_ha and normalizes minimal critical", {
  # Minimal critical layer (value + source_area_ha only) defaults metadata cleanly.
  min_crit <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    value = 50,
    source_area_ha = 100
  )
  # Surplus with surplus_kgn_ha only (no surplus_n_t): 80 kg/ha * 50 ha / 1000 = 4 t.
  surp_rate <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~surplus_kgn_ha,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2015L, 50,       80,
    0.25, 0.25, "ARM-1991-2025", 2513L,          2015L, 50,       40
  )
  surp_mass <- dplyr::mutate(
    surp_rate,
    surplus_n_t = .data$surplus_kgn_ha * .data$area_ha / 1000
  ) |>
    dplyr::select(-"surplus_kgn_ha")

  out_rate <- whep::build_n_boundary_exceedance(
    surplus = surp_rate,
    critical = min_crit,
    land_use = "ara",
    resolution = "grid",
    actual_year = 2015L,
    critical_reference_year = 2010L
  )
  out_mass <- whep::build_n_boundary_exceedance(
    surplus = surp_mass,
    critical = min_crit,
    land_use = "ara",
    resolution = "grid",
    actual_year = 2015L,
    critical_reference_year = 2010L
  )
  testthat::expect_equal(out_rate, out_mass, tolerance = 1e-12)
  testthat::expect_equal(out_rate$actual_n_t, c(4, 2))
  testthat::expect_equal(sum(out_rate$exceedance_n_t), 1)
  testthat::expect_true(all(is.na(out_rate$image_region)))
  testthat::expect_true(all(out_rate$critical_threshold == "mi"))

  # Missing both surplus_n_t and surplus_kgn_ha aborts.
  no_mass <- dplyr::select(surp_rate, -"surplus_kgn_ha")
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surplus = no_mass,
      critical = min_crit,
      land_use = "ara",
      resolution = "cell",
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    "surplus_kgn_ha"
  )
})

testthat::test_that("build_n_boundary_exceedance validates arguments, years, critical metadata, and coordinates", {
  surp <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 2511L,
    year = 2015L,
    area_ha = 50,
    surplus_n_t = 4,
    n_input_std_t = 4
  )
  crit <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    value = 50,
    source_area_ha = 100,
    image_region = 11L,
    critical_var = "critical_n_surplus",
    critical_land_use = "ara",
    critical_threshold = "mi",
    critical_year = 2010L
  )

  # Missing surplus or critical.
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surplus = NULL,
      critical = crit,
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    "required"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surplus = surp,
      critical = NULL,
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    "required"
  )
  # Invalid metric / scenario.
  testthat::expect_error(
    whep::build_n_boundary_exceedance(surp, crit, metric = "bogus"),
    "metric"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp,
      crit,
      allocation_scenario = "bogus"
    ),
    "allocation_scenario"
  )
  # Invalid actual_year / critical_reference_year / critical$critical_year.
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp,
      crit,
      actual_year = 2016L,
      critical_reference_year = 2010L
    ),
    "actual_year"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp,
      crit,
      actual_year = c(2015L, 2016L),
      critical_reference_year = 2010L
    ),
    "actual_year"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp,
      crit,
      actual_year = 2015L,
      critical_reference_year = 2015L
    ),
    "2010"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp,
      dplyr::mutate(crit, critical_year = 2015L),
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    "2010"
  )
  # Mismatched impact_scope, critical_var, critical_land_use.
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp,
      crit,
      impact_scope = "gw",
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    "impact scope"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp,
      crit,
      metric = "input",
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    "critical_n_input"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp,
      dplyr::mutate(crit, critical_land_use = "igl"),
      land_use = "ara",
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    "land_use"
  )
  # Invalid source_area_ha, image_region, and out-of-range coordinates.
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp,
      dplyr::mutate(crit, source_area_ha = -10),
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    "non-negative"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp,
      dplyr::mutate(crit, source_area_ha = Inf),
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    "non-negative"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp,
      dplyr::mutate(crit, image_region = 27L),
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    "1--26"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      dplyr::mutate(surp, lon = 180.25),
      crit,
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    "0.5-degree"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      dplyr::mutate(surp, lat = NA_real_),
      crit,
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    "0.5-degree"
  )
})

testthat::test_that("unsplit negative_critical = 'clamp' satisfies within-boundary and overshoot invariants", {
  # Four cells covering negative/positive critical x negative/positive actual + NA critical.
  surp <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~surplus_n_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2015L, 50,       3,
    0.25, 0.25, "ARM-1991-2025", 2513L,          2015L, 50,       1,
    0.75, 0.25, "ARM-1991-2025", 2511L,          2015L, 50,       -3,
    1.25, 0.25, "ARM-1991-2025", 2511L,          2015L, 50,       6,
    1.75, 0.25, "ARM-1991-2025", 2511L,          2015L, 50,       2
  )
  crit <- tibble::tribble(
    ~lon, ~lat, ~value,   ~source_area_ha, ~image_region,
    0.25, 0.25, -20,      100,             11L,
    0.75, 0.25, -20,      100,             11L,
    1.25, 0.25, 50,       100,             11L,
    1.75, 0.25, NA_real_, 100,             11L
  )

  keep_c <- whep::build_n_boundary_exceedance(
    surp,
    crit,
    land_use = "ara",
    resolution = "cell",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    negative_critical = "keep"
  )
  clamp_c <- whep::build_n_boundary_exceedance(
    surp,
    crit,
    land_use = "ara",
    resolution = "cell",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    negative_critical = "clamp"
  )
  clamp_g <- whep::build_n_boundary_exceedance(
    surp,
    crit,
    land_use = "ara",
    resolution = "grid",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    negative_critical = "clamp"
  )

  # Clamp preserves deposited rate in source_critical_kgn_ha, floors negatives to 0, keeps NA missing.
  testthat::expect_identical(
    clamp_c$source_critical_kgn_ha,
    c(-20, -20, 50, NA_real_)
  )
  testthat::expect_identical(clamp_c$critical_kgn_ha, c(0, 0, 50, NA_real_))
  testthat::expect_identical(
    clamp_c$coverage_state[4L],
    "missing_critical"
  )
  valid <- clamp_c$coverage_state == "valid"
  testthat::expect_true(all(
    clamp_c$cell_positive_overshoot_n_t[valid] <=
      keep_c$cell_positive_overshoot_n_t[valid] + 1e-12
  ))

  # Algebraic invariant on every defined crop row: exceedance + within_boundary == actual.
  testthat::expect_equal(
    clamp_g$exceedance_n_t + clamp_g$within_boundary_n_t,
    clamp_g$actual_n_t,
    tolerance = 1e-12
  )
  by_cell <- dplyr::summarise(
    clamp_g,
    wb = sum(.data$within_boundary_n_t),
    act = dplyr::first(.data$cell_actual_n_t),
    crit = dplyr::first(.data$cell_critical_n_t),
    .by = "lon"
  )
  testthat::expect_equal(
    by_cell$wb,
    pmin(by_cell$act, by_cell$crit),
    tolerance = 1e-12
  )
  # Cell 0.25 (actual +4, clamped crit 0) -> wb = 0; cell 0.75 (actual -3, crit 0) -> wb = -3.
  testthat::expect_equal(by_cell$wb[by_cell$lon == 0.25], 0)
  testthat::expect_equal(by_cell$wb[by_cell$lon == 0.75], -3)
})

testthat::test_that("binding validation guards mismatches and supports clamp and non-mi scopes", {
  surp <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 2511L,
    year = 2015L,
    area_ha = 100,
    surplus_n_t = 4
  )
  crit_mi <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    value = -20,
    source_area_ha = 100,
    image_region = 11L,
    critical_var = "critical_n_surplus",
    critical_land_use = "ara",
    critical_threshold = "mi",
    critical_year = 2010L
  )
  cid <- whep:::.nbx_add_cell_key(crit_mi, "test")$cell_id
  binding_ok <- tibble::tibble(
    cell_id = cid,
    binding_threshold = "surface_water",
    binding_matches_mi = TRUE,
    critical_mi_kgn_ha = -20,
    critical_land_use = "ara"
  )

  # Under negative_critical = "clamp", binding still matches unclamped source_critical_kgn_ha.
  res_clamp <- whep::build_n_boundary_exceedance(
    surp,
    crit_mi,
    land_use = "ara",
    resolution = "cell",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    negative_critical = "clamp",
    binding = binding_ok
  )
  testthat::expect_identical(res_clamp$binding_threshold, "surface_water")
  testthat::expect_true(res_clamp$binding_matches_mi)

  # Non-mi scope ("gw") does not compare critical_mi_kgn_ha against gw value.
  crit_gw <- dplyr::mutate(crit_mi, value = 40, critical_threshold = "gw")
  res_gw <- whep::build_n_boundary_exceedance(
    surp,
    crit_gw,
    land_use = "ara",
    impact_scope = "gw",
    resolution = "cell",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    binding = binding_ok
  )
  testthat::expect_identical(res_gw$binding_threshold, "surface_water")

  # Failure branches: missing col, wrong land_use, duplicate cell_id, mi value mismatch.
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp,
      crit_mi,
      land_use = "ara",
      resolution = "cell",
      actual_year = 2015L,
      critical_reference_year = 2010L,
      binding = dplyr::select(binding_ok, -"binding_threshold")
    ),
    "binding_threshold"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp,
      crit_mi,
      land_use = "ara",
      resolution = "cell",
      actual_year = 2015L,
      critical_reference_year = 2010L,
      binding = dplyr::mutate(binding_ok, critical_land_use = "all")
    ),
    "land_use"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp,
      crit_mi,
      land_use = "ara",
      resolution = "cell",
      actual_year = 2015L,
      critical_reference_year = 2010L,
      binding = dplyr::bind_rows(binding_ok, binding_ok)
    ),
    "duplicate"
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp,
      crit_mi,
      land_use = "ara",
      resolution = "cell",
      actual_year = 2015L,
      critical_reference_year = 2010L,
      binding = dplyr::mutate(binding_ok, critical_mi_kgn_ha = 99)
    ),
    "critical_mi_kgn_ha"
  )
})

testthat::test_that("grassland-split validation covers class/budget/layer defects and edge states", {
  base_cls <- .gs_classes()
  cls_2015 <- base_cls[base_cls$year == 2015L, ]
  bad_cases <- list(
    dplyr::mutate(base_cls, cell_id = .data$cell_id + 1L),
    dplyr::bind_rows(base_cls, cls_2015[1L, ]),
    dplyr::mutate(base_cls, method_grassland_split = "invented"),
    dplyr::mutate(base_cls, image_class_2010 = "savanna"),
    dplyr::mutate(base_cls, a_crop_ha = -1),
    dplyr::mutate(
      base_cls,
      whep_grass_ha = dplyr::if_else(
        .data$method_grassland_split == "no_image_grassland",
        -5,
        .data$whep_grass_ha
      )
    ),
    dplyr::mutate(
      base_cls,
      grass_ha_image = dplyr::if_else(
        .data$method_grassland_split == "no_image_grassland",
        10,
        .data$grass_ha_image
      )
    ),
    dplyr::mutate(
      base_cls,
      image_class_2010 = dplyr::if_else(
        .data$cell_id == .gs_cell_id("A"),
        NA_character_,
        .data$image_class_2010
      )
    )
  )
  for (bad_cls in bad_cases) {
    testthat::expect_error(
      .gs_run("cell", grassland = .gs_grassland(classes = bad_cls)),
      class = "whep_nbx_grassland_bad_classes"
    )
  }

  # Duplicated cell_id in extensive_budget and in critical_ara.
  dup_bud <- dplyr::bind_rows(.gs_budget(), .gs_budget()[1L, ])
  testthat::expect_error(
    .gs_run("cell", grassland = .gs_grassland(budget = dup_bud)),
    class = "whep_nbx_grassland_bad_budget"
  )
  dup_ara <- .gs_grassland()
  dup_ara$critical_ara <- dplyr::bind_rows(
    dup_ara$critical_ara,
    dup_ara$critical_ara[1L, ]
  )
  testthat::expect_error(
    .gs_run("cell", grassland = dup_ara),
    class = "whep_nbx_grassland_bad_layer"
  )

  # critical_ara with critical_kgn_ha instead of value works cleanly.
  alt_ara <- .gs_grassland()
  alt_ara$critical_ara <- dplyr::rename(
    alt_ara$critical_ara,
    critical_kgn_ha = "value"
  )
  out_alt <- suppressMessages(.gs_run("cell", grassland = alt_ara))
  testthat::expect_equal(out_alt, .gs_split("cell"), tolerance = 1e-12)

  # Unclassified cropland cell G missing its ara_rate reports missing_critical.
  no_g_ara <- .gs_grassland()
  no_g_ara$critical_ara <- dplyr::filter(
    no_g_ara$critical_ara,
    .data$lon != .gs_lon()[["G"]]
  )
  out_nog <- suppressMessages(.gs_run("cell", grassland = no_g_ara))
  g_row <- .gs_cell(out_nog, "G")
  testthat::expect_identical(g_row$managed_coverage_state, "missing_critical")
  testthat::expect_identical(g_row$method_allowance_managed, "none")
  testthat::expect_identical(g_row$coverage_state, "missing_critical")

  # NA actual pressure in one row of split cell B yields missing_actual cleanly.
  na_surp <- .gs_surplus()
  b_idx <- which(na_surp$lon == .gs_lon()[["B"]])[1L]
  na_surp$surplus_n_t[b_idx] <- NA_real_
  out_na <- suppressMessages(whep::build_n_boundary_exceedance(
    surplus = na_surp,
    critical = .gs_critical(),
    land_use = "all",
    resolution = "cell",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland = .gs_grassland()
  ))
  b_na <- .gs_cell(out_na, "B")
  testthat::expect_identical(b_na$coverage_state, "missing_actual")
  testthat::expect_true(is.na(b_na$managed_actual_n_t))
  testthat::expect_true(is.na(b_na$extensive_actual_n_t))

  # Split + regime_comparison = "separate" + rowless extensive component reconciles.
  sep_surp <- dplyr::filter(
    .gs_surplus(),
    !(.data$lon == .gs_lon()[["B"]] & .data$item_cbs_code == 3000L)
  ) |>
    dplyr::mutate(water_regime = "rainfed")
  sep_cell <- suppressMessages(whep::build_n_boundary_exceedance(
    surplus = sep_surp,
    critical = .gs_critical(),
    land_use = "all",
    resolution = "cell",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland = .gs_grassland(),
    regime_comparison = "separate"
  ))
  sep_grid <- suppressMessages(whep::build_n_boundary_exceedance(
    surplus = sep_surp,
    critical = .gs_critical(),
    land_use = "all",
    resolution = "grid",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland = .gs_grassland(),
    regime_comparison = "separate"
  ))
  valid_sc <- dplyr::filter(sep_cell, .data$coverage_state == "valid")
  testthat::expect_equal(
    sum(sep_grid$critical_n_t) + sum(sep_grid$unallocated_critical_n_t),
    sum(valid_sc$cell_critical_n_t),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(sep_grid$exceedance_n_t) +
      sum(sep_grid$unallocated_positive_overshoot_n_t),
    sum(valid_sc$cell_positive_overshoot_n_t),
    tolerance = 1e-12
  )
})

testthat::test_that("zero-row filtered surplus, data.table inputs, NA-key aggregate, and pathway helpers work cleanly", {
  # 1. 0-row filtered surplus across all resolutions (netted, separate, and split).
  grass_only <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 3000L,
    year = 2015L,
    water_regime = "rainfed",
    area_ha = 50,
    surplus_n_t = 4
  )
  crit_ara <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    value = 50,
    source_area_ha = 100,
    image_region = 11L,
    critical_var = "critical_n_surplus",
    critical_land_use = "ara",
    critical_threshold = "mi",
    critical_year = 2010L
  )
  for (rc in c("netted", "separate")) {
    c0 <- whep::build_n_boundary_exceedance(
      grass_only,
      crit_ara,
      land_use = "ara",
      resolution = "cell",
      actual_year = 2015L,
      critical_reference_year = 2010L,
      regime_comparison = rc
    )
    testthat::expect_identical(nrow(c0), 1L)
    testthat::expect_identical(c0$coverage_state, "missing_actual")
    for (res in c("grid", "polity", "country", "image_region")) {
      r0 <- whep::build_n_boundary_exceedance(
        grass_only,
        crit_ara,
        land_use = "ara",
        resolution = res,
        actual_year = 2015L,
        critical_reference_year = 2010L,
        regime_comparison = rc
      )
      testthat::expect_identical(nrow(r0), 0L)
    }
  }

  # 2. data.table inputs remain immutable across unsplit and split runs.
  dt_s <- data.table::as.data.table(.gs_surplus())
  dt_c <- data.table::as.data.table(.gs_critical())
  dt_g <- lapply(.gs_grassland(), data.table::as.data.table)
  snap_s <- serialize(dt_s, NULL)
  snap_c <- serialize(dt_c, NULL)
  snap_g <- lapply(dt_g, serialize, NULL)
  out_dt <- suppressMessages(whep::build_n_boundary_exceedance(
    surplus = dt_s,
    critical = dt_c,
    land_use = "all",
    resolution = "grid",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland = dt_g
  ))
  testthat::expect_identical(serialize(dt_s, NULL), snap_s)
  testthat::expect_identical(serialize(dt_c, NULL), snap_c)
  for (nm in names(dt_g)) {
    testthat::expect_identical(serialize(dt_g[[nm]], NULL), snap_g[[nm]])
  }
  testthat::expect_null(attr(out_dt, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(out_dt, .gs_split("grid"), tolerance = 1e-12)

  # 3. .nbx_aggregate handles NA keys (cell_residual rows) with multi-method collapse.
  na_key_tbl <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~year, ~actual_n_t, ~method_grassland_split,
    NA_character_,   NA_integer_,    2015L, 0,           "no_grassland",
    "ESP-1800-2025", 2511L,          2015L, 1,           "b_method",
    NA_character_,   NA_integer_,    2015L, 0,           "image2010_density_rank",
    "ESP-1800-2025", 2511L,          2015L, 2,           "a_method"
  )
  agg_na <- whep:::.nbx_aggregate(
    na_key_tbl,
    c("polity_code", "item_cbs_code", "year")
  )
  testthat::expect_identical(nrow(agg_na), 2L)
  testthat::expect_identical(
    agg_na$method_grassland_split,
    c("image2010_density_rank;no_grassland", "a_method;b_method")
  )

  # 4. .n_join_critical_complete passes on covered or zero-area rows, aborts on uncovered positive area.
  x_cov <- tibble::tribble(
    ~lon, ~lat, ~area_ha,
    0.25, 0.25, 10,
    0.75, 0.25, 0
  )
  c_cov <- tibble::tibble(lon = 0.25, lat = 0.25, crit = 50)
  j_ok <- whep:::.n_join_critical_complete(x_cov, c_cov, "crit", "test_layer")
  testthat::expect_equal(j_ok$crit, c(50, NA_real_))

  x_uncov <- tibble::tribble(
    ~lon, ~lat, ~area_ha,
    0.25, 0.25, 10,
    0.75, 0.25, 25
  )
  testthat::expect_error(
    whep:::.n_join_critical_complete(x_uncov, c_cov, "crit", "test_layer"),
    "0.75, 0.25"
  )

  # 5. .n_exceed_split covers all regimes and obeys [0, 1] bounds.
  act_v <- c(-5, 0, 10, 50, 100, 20, NA_real_)
  crt_v <- c(10, 10, 50, 50, 40, -10, 10)
  sp <- whep:::.n_exceed_split(act_v, crt_v)
  testthat::expect_equal(sp[1:6], c(0, 0, 0, 0, 0.6, 1), tolerance = 1e-12)
  testthat::expect_true(is.na(sp[7L]))
  testthat::expect_true(all(sp[1:6] >= 0 & sp[1:6] <= 1))
})

testthat::test_that("build_n_boundary_exceedance carries restricted provenance from all inputs and resolutions", {
  mark_only <- function(df) {
    whep::whep_carry_access(
      dplyr::mutate(df, data_access = "restricted")
    ) |>
      dplyr::select(-"data_access")
  }

  surp_pub <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 2511L,
    year = 2015L,
    area_ha = 100,
    surplus_n_t = 4
  )
  crit_pub <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    value = 50,
    source_area_ha = 100,
    image_region = 11L,
    critical_var = "critical_n_surplus",
    critical_land_use = "ara",
    critical_threshold = "mi",
    critical_year = 2010L
  )
  cid <- whep:::.nbx_add_cell_key(crit_pub, "test")$cell_id
  bind_pub <- tibble::tibble(
    cell_id = cid,
    binding_threshold = "surface_water",
    binding_matches_mi = TRUE,
    critical_mi_kgn_ha = 50,
    critical_land_use = "ara"
  )

  # Restricted surplus, critical, and binding propagate across all 5 resolutions.
  resolutions <- c("cell", "grid", "polity", "country", "image_region")
  for (res in resolutions) {
    out_s <- whep::build_n_boundary_exceedance(
      mark_only(surp_pub),
      crit_pub,
      land_use = "ara",
      resolution = res,
      actual_year = 2015L,
      critical_reference_year = 2010L
    )
    out_c <- whep::build_n_boundary_exceedance(
      surp_pub,
      mark_only(crit_pub),
      land_use = "ara",
      resolution = res,
      actual_year = 2015L,
      critical_reference_year = 2010L
    )
    out_b <- whep::build_n_boundary_exceedance(
      surp_pub,
      crit_pub,
      land_use = "ara",
      resolution = res,
      actual_year = 2015L,
      critical_reference_year = 2010L,
      binding = mark_only(bind_pub)
    )
    testthat::expect_identical(whep::whep_data_access(out_s), "restricted")
    testthat::expect_identical(whep::whep_data_access(out_c), "restricted")
    testthat::expect_identical(whep::whep_data_access(out_b), "restricted")
  }

  # Restricted grassland list element propagates under grassland_split = "image_density".
  gs_r <- .gs_grassland()
  gs_r$classes <- mark_only(gs_r$classes)
  out_gs_c <- suppressMessages(whep::build_n_boundary_exceedance(
    surplus = .gs_surplus(),
    critical = .gs_critical(),
    land_use = "all",
    resolution = "cell",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland = gs_r
  ))
  out_gs_g <- suppressMessages(whep::build_n_boundary_exceedance(
    surplus = .gs_surplus(),
    critical = .gs_critical(),
    land_use = "all",
    resolution = "grid",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland = gs_r
  ))
  testthat::expect_identical(whep::whep_data_access(out_gs_c), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_gs_g), "restricted")

  # 0-row filtered output still preserves restricted provenance.
  grass_only_r <- mark_only(dplyr::mutate(surp_pub, item_cbs_code = 3000L))
  out_zero <- whep::build_n_boundary_exceedance(
    grass_only_r,
    crit_pub,
    land_use = "ara",
    resolution = "polity",
    actual_year = 2015L,
    critical_reference_year = 2010L
  )
  testthat::expect_identical(nrow(out_zero), 0L)
  testthat::expect_identical(whep::whep_data_access(out_zero), "restricted")

  # Shared cross-file helpers .nbx_resolve and .n_join_critical_complete preserve access.
  j_r <- whep:::.n_join_critical_complete(
    tibble::tibble(lon = 0.25, lat = 0.25, area_ha = 10),
    mark_only(tibble::tibble(lon = 0.25, lat = 0.25, crit = 50)),
    "crit",
    "test_layer"
  )
  testthat::expect_identical(whep::whep_data_access(j_r), "restricted")
})

testthat::test_that("infinite actual pressure is rejected and NaN never leaks into cell_actual_n_t", {
  crit_pub <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    value = 50,
    source_area_ha = 100,
    image_region = 11L,
    critical_var = "critical_n_surplus",
    critical_land_use = "ara",
    critical_threshold = "mi",
    critical_year = 2010L
  )
  # c(Inf, -Inf) previously passed anyNA(act) == FALSE and leaked NaN.
  surp_inf <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~surplus_n_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2015L, 50,       Inf,
    0.25, 0.25, "ARM-1991-2025", 2513L,          2015L, 50,       -Inf
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp_inf,
      crit_pub,
      land_use = "ara",
      resolution = "cell",
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    class = "whep_nbx_infinite_actual"
  )

  # Single Inf or -Inf also aborts cleanly (both surplus and input metrics).
  surp_pos_inf <- dplyr::mutate(surp_inf[1L, ], surplus_n_t = Inf)
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surp_pos_inf,
      crit_pub,
      land_use = "ara",
      resolution = "cell",
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    class = "whep_nbx_infinite_actual"
  )
  inp_inf <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 2511L,
    year = 2015L,
    area_ha = 50,
    n_input_std_t = -Inf
  )
  crit_inp <- dplyr::mutate(crit_pub, critical_var = "critical_n_input")
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      inp_inf,
      crit_inp,
      land_use = "ara",
      metric = "input",
      resolution = "cell",
      actual_year = 2015L,
      critical_reference_year = 2010L
    ),
    class = "whep_nbx_infinite_actual"
  )

  # Direct internal helper calls on c(Inf, -Inf) also normalize NaN to NA_real_.
  act_inf <- whep:::.nbx_add_cell_key(
    dplyr::rename(surp_inf, actual_n_t = "surplus_n_t"),
    "test"
  )
  sup_one <- whep:::.nbx_normalize_critical(crit_pub, "surplus", "ara", NULL) |>
    whep:::.nbx_prepare_critical()
  built <- whep:::.nbx_build_cells(act_inf, sup_one, 2015L, "surplus", "ara")
  testthat::expect_true(is.na(built$cell_actual_n_t))
  testthat::expect_false(is.nan(built$cell_actual_n_t))
  testthat::expect_identical(built$coverage_state, "missing_actual")

  act_sp <- dplyr::mutate(act_inf, boundary_component = "managed")
  key_cols <- c("cell_id", "source_row", "source_col", "lon", "lat")
  sp_out <- whep:::.nbsp_split_pressure_dt(act_sp, key_cols)
  testthat::expect_true(is.na(sp_out$managed_actual_n_t))
  testthat::expect_false(is.nan(sp_out$managed_actual_n_t))
})

testthat::test_that("0-row critical normalization preserves character type and data.table inputs stay clean", {
  crit_0 <- tibble::tibble(
    lon = double(),
    lat = double(),
    value = double(),
    source_area_ha = double(),
    image_region = integer()
  )
  norm_0 <- whep:::.nbx_normalize_critical(crit_0, "surplus", "ara", NULL)
  testthat::expect_type(norm_0$critical_state, "character")

  # data.table inputs across all 5 resolutions (non-empty and 0-row filtered)
  # neither crash nor leak .internal.selfref.
  surp_dt <- data.table::data.table(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 2511L,
    year = 2015L,
    area_ha = 100,
    surplus_n_t = 4
  )
  surp_dt0 <- data.table::copy(surp_dt)[, item_cbs_code := 3000L]
  crit_dt <- data.table::data.table(
    lon = 0.25,
    lat = 0.25,
    value = 50,
    source_area_ha = 100,
    image_region = 11L,
    critical_var = "critical_n_surplus",
    critical_land_use = "ara",
    critical_threshold = "mi",
    critical_year = 2010L
  )
  for (res in c("cell", "grid", "polity", "country", "image_region")) {
    out_ne <- whep::build_n_boundary_exceedance(
      surp_dt,
      crit_dt,
      land_use = "ara",
      resolution = res,
      actual_year = 2015L,
      critical_reference_year = 2010L
    )
    out_0 <- whep::build_n_boundary_exceedance(
      surp_dt0,
      crit_dt,
      land_use = "ara",
      resolution = res,
      actual_year = 2015L,
      critical_reference_year = 2010L
    )
    testthat::expect_null(attr(out_ne, ".internal.selfref", exact = TRUE))
    testthat::expect_null(attr(out_0, ".internal.selfref", exact = TRUE))
  }
})

testthat::test_that(".nbsp_join_valid_cells matches dplyr::inner_join when join keys contain NA", {
  val_cols <- whep:::.nbx_attribution_cell_cols()
  key_cols <- c("cell_id", "source_row", "source_col", "lon", "lat", "year")

  act <- tibble::tibble(
    cell_id = c(1L, 2L),
    source_row = c(1L, 2L),
    source_col = c(1L, 2L),
    lon = c(-3.75, -3.25),
    lat = c(40.25, 40.25),
    year = c(2010L, NA_integer_),
    actual_n_t = c(10, 20)
  )
  val <- tibble::tibble(
    cell_id = c(1L, 2L),
    source_row = c(1L, 2L),
    source_col = c(1L, 2L),
    lon = c(-3.75, -3.25),
    lat = c(40.25, 40.25),
    year = c(2010L, NA_integer_)
  )
  for (cn in setdiff(val_cols, names(val))) {
    val[[cn]] <- 1
  }

  # Mixed valid + NA key must not fabricate a phantom all-NA row.
  ref_mix <- dplyr::inner_join(
    act,
    dplyr::select(val, dplyr::all_of(val_cols)),
    by = key_cols,
    relationship = "many-to-one"
  )
  got_mix <- whep:::.nbsp_join_valid_cells(act, val)
  testthat::expect_identical(got_mix, ref_mix)

  # All-NA key must not crash on if (!any(ok)).
  ref_one <- dplyr::inner_join(
    act[2L, ],
    dplyr::select(val, dplyr::all_of(val_cols)),
    by = key_cols,
    relationship = "many-to-one"
  )
  got_one <- whep:::.nbsp_join_valid_cells(act[2L, ], val)
  testthat::expect_identical(got_one, ref_one)

  # Mismatched NA vs finite key must return 0 rows cleanly.
  val_fin <- dplyr::mutate(val, year = c(2010L, 2011L))
  ref_zero <- dplyr::inner_join(
    act[2L, ],
    dplyr::select(val_fin, dplyr::all_of(val_cols)),
    by = key_cols,
    relationship = "many-to-one"
  )
  got_zero <- whep:::.nbsp_join_valid_cells(act[2L, ], val_fin)
  testthat::expect_identical(got_zero, ref_zero)

  # NA cell_id also matches dplyr::inner_join exactly.
  act_cid <- dplyr::mutate(act, cell_id = c(1L, NA_integer_), year = 2010L)
  val_cid <- dplyr::mutate(val, cell_id = c(1L, NA_integer_), year = 2010L)
  ref_cid <- dplyr::inner_join(
    act_cid,
    dplyr::select(val_cid, dplyr::all_of(val_cols)),
    by = key_cols,
    relationship = "many-to-one"
  )
  got_cid <- whep:::.nbsp_join_valid_cells(act_cid, val_cid)
  testthat::expect_identical(got_cid, ref_cid)
})
