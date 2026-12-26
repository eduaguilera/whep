# Tests for build_carbon_inputs() (Module B, Task B2c-4): assemble the
# per-land-use-class carbon-input layer build_carbon_balance() consumes, by
# aggregating the per-crop cropland inputs (build_soil_carbon_inputs) to the
# cropland class and row-binding the grassland and natural inputs
# (build_grass_natural_carbon_inputs). All densities in MgC/ha/yr.

# -- Fixtures -----------------------------------------------------------------

# Per-crop cropland soil carbon inputs (build_soil_carbon_inputs grid output):
# two crops in one cell, differing per-ha C and humified fraction.
.ci_cropland_fixture <- function() {
  tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_prod_code, ~year,
    ~residue_c_mgc_ha_yr, ~root_c_mgc_ha_yr, ~manure_c_mgc_ha_yr,
    ~total_c_input_mgc_ha_yr, ~humified_fraction, ~method_c_input,
    ~crop_area_ha,
    0.25, 0.25, 1L, "15", 2000L, 1.5, 1.0, 0.5, 3.0, 0.20, "humified_weighted",
    30,
    0.25, 0.25, 1L, "27", 2000L, 1.0, 0.5, 0.5, 2.0, 0.10, "humified_weighted",
    10
  )
}

# Per cell-crop harvested area (ha), used to area-weight the crop densities up
# to the cropland class. Static (time-invariant), matching the crop_patterns
# spatialization, so it carries no year key.
.ci_crop_area_fixture <- function() {
  tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_prod_code, ~crop_area_ha,
    0.25, 0.25, 1L, "15", 30,
    0.25, 0.25, 1L, "27", 10
  )
}

# Grassland + natural class inputs (build_grass_natural_carbon_inputs grid).
.ci_grass_natural_fixture <- function() {
  tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~land_use,
    ~c_input_mgc_ha_yr, ~humified_fraction, ~method_c_input,
    0.25, 0.25, 1L, 2000L, "grassland", 4.0, 0.1153467, "lpjml_npp_minus_harvest",
    0.25, 0.25, 1L, 2000L, "natural", 6.0, 0.325, "lpjml_npp_minus_harvest"
  )
}

.ci_test_data <- function() {
  list(
    cropland = .ci_cropland_fixture(),
    crop_area = .ci_crop_area_fixture(),
    grass_natural = .ci_grass_natural_fixture()
  )
}


# The single-cropland-class path, named explicitly. These tests predate crop
# groups and check the collapse of per-crop densities to ONE cropland class;
# the package default is now `rotation_groups`, which resolves each crop's
# irrigated share from the pinned spatialization inputs and so cannot run in
# an offline test that injects only `cropland`. Tests of the grouped path
# live in test_carbon_inputs_groups.R, where the share layer is injected.
.ci_single <- function(...) {
  whep::build_carbon_inputs(..., crop_groups = list(method = "none"))
}

# -- Cropland aggregation -----------------------------------------------------

test_that("cropland class = area-weighted per-ha C, C-weighted humification", {
  out <- .ci_single(resolution = "grid", data = .ci_test_data())
  crop <- dplyr::filter(out, land_use == "cropland")
  # Area-weighted per-ha C: (3.0*30 + 2.0*10) / (30+10) = 110/40 = 2.75.
  testthat::expect_equal(crop$c_input_mgc_ha_yr, 2.75, tolerance = 1e-9)
  # C-weighted humified fraction: weight by carbon MASS (C/ha * area):
  # mass15 = 3.0*30 = 90, mass27 = 2.0*10 = 20. hf = (90*0.2 + 20*0.1)/110.
  expected_hf <- (90 * 0.20 + 20 * 0.10) / 110
  testthat::expect_equal(crop$humified_fraction, expected_hf, tolerance = 1e-9)
})

test_that("year-varying crop areas weight only their matching input year", {
  cropland <- tidyr::expand_grid(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_prod_code = c("15", "27"),
    year = c(2000L, 2001L)
  ) |>
    dplyr::mutate(
      total_c_input_mgc_ha_yr = dplyr::if_else(
        .data$item_prod_code == "15",
        1,
        9
      ),
      humified_fraction = 0.2
    )
  crop_area <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha,
    0.25, 0.25, "ARM-1991-2025", "15",            2000L, 90,
    0.25, 0.25, "ARM-1991-2025", "27",            2000L, 10,
    0.25, 0.25, "ARM-1991-2025", "15",            2001L, 10,
    0.25, 0.25, "ARM-1991-2025", "27",            2001L, 90
  )

  out <- whep:::.ci_cropland_class(cropland, crop_area, basis = "static") |>
    dplyr::arrange(.data$year)

  testthat::expect_equal(out$c_input_mgc_ha_yr, c(1.8, 8.2))
  testthat::expect_equal(out$class_area_ha, c(100, 100))
})

test_that("output carries every class with the balance c_inputs schema", {
  testthat::skip_if_not_installed("pointblank")
  out <- .ci_single(resolution = "grid", data = .ci_test_data())
  pointblank::expect_col_exists(
    out,
    c(
      "lon",
      "lat",
      "polity_code",
      "year",
      "land_use",
      "c_input_mgc_ha_yr",
      "humified_fraction"
    )
  )
  testthat::expect_setequal(
    unique(out$land_use),
    c("cropland", "grassland", "natural")
  )
  # Grassland + natural pass through build_grass_natural values unchanged.
  gr <- dplyr::filter(out, land_use == "grassland")
  testthat::expect_equal(gr$c_input_mgc_ha_yr, 4.0, tolerance = 1e-9)
})

test_that("build_carbon_inputs output joins into build_carbon_balance", {
  # The assembled c_inputs must satisfy build_carbon_balance's join contract:
  # (lon, lat, area_code, year, land_use) with c_input_mgc_ha_yr +
  # humified_fraction. Build a matching land-use + climate + clay and run.
  c_inputs <- .ci_single(
    resolution = "grid",
    data = .ci_test_data()
  )
  land_use <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~land_use, ~area_ha,
    0.25, 0.25, 1L, 2000L, "cropland", 40,
    0.25, 0.25, 1L, 2000L, "grassland", 30,
    0.25, 0.25, 1L, 2000L, "natural", 30
  )
  climate <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    year = 2000L,
    climate_modifier = 1
  )
  clay <- tibble::tibble(lon = 0.25, lat = 0.25, clay_pct = 20)
  cb <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = list(
      c_inputs = c_inputs,
      land_use = land_use,
      climate = climate,
      clay = clay
    )
  )
  testthat::expect_true(all(cb$stock_mgc_ha >= 0))
  testthat::expect_setequal(
    unique(cb$land_use),
    c("cropland", "grassland", "natural")
  )
})

test_that("polity resolution aggregates cropland conserving carbon mass", {
  grid <- .ci_single(resolution = "grid", data = .ci_test_data())
  pol <- .ci_single(
    resolution = "polity",
    data = .ci_test_data()
  )
  # Single cell so the cropland per-ha density is identical at both grains.
  grid_crop <- dplyr::filter(grid, land_use == "cropland")$c_input_mgc_ha_yr
  pol_crop <- dplyr::filter(pol, land_use == "cropland")$c_input_mgc_ha_yr
  testthat::expect_equal(pol_crop, grid_crop, tolerance = 1e-9)
  testthat::expect_false(rlang::has_name(pol, "lon"))
})

# Two cropland cells in one polity: a cropland-heavy cell (90 ha) with a low
# per-ha density (1.0) and a cropland-light cell (10 ha) with a high per-ha
# density (4.0). One crop per cell, so the cell density equals its crop density
# and the cell cropland area equals its crop area. A plain (unweighted) mean
# would return (1.0 + 4.0) / 2 = 2.5 and overstate the polity carbon input; the
# correct area-weighted density is (1.0*90 + 4.0*10) / 100 = 1.3.
.ci_two_cell_data <- function() {
  cropland <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_prod_code, ~year,
    ~total_c_input_mgc_ha_yr, ~humified_fraction, ~method_c_input,
    ~crop_area_ha,
    0.25, 0.25, 1L, "15", 2000L, 1.0, 0.20, "humified_weighted", 90,
    0.75, 0.25, 1L, "27", 2000L, 4.0, 0.10, "humified_weighted", 10
  )
  crop_area <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_prod_code, ~crop_area_ha,
    0.25, 0.25, 1L, "15", 90,
    0.75, 0.25, 1L, "27", 10
  )
  grass_natural <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~land_use,
    ~c_input_mgc_ha_yr, ~humified_fraction, ~method_c_input,
    0.25, 0.25, 1L, 2000L, "grassland", 4.0, 0.1153467, "lpjml_npp_minus_harvest",
    0.75, 0.25, 1L, 2000L, "grassland", 2.0, 0.1153467, "lpjml_npp_minus_harvest"
  )
  land_use <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~land_use, ~area_ha,
    0.25, 0.25, 1L, 2000L, "grassland", 90,
    0.75, 0.25, 1L, 2000L, "grassland", 10
  )
  list(
    cropland = cropland,
    crop_area = crop_area,
    grass_natural = grass_natural,
    land_use = land_use
  )
}

test_that("polity cropland density is area-weighted, not a plain mean", {
  pol <- .ci_single(
    resolution = "polity",
    data = .ci_two_cell_data()
  )
  crop <- dplyr::filter(pol, land_use == "cropland")
  # Area-weighted: (1.0*90 + 4.0*10) / (90+10) = 130/100 = 1.3, not mean 2.5.
  testthat::expect_equal(crop$c_input_mgc_ha_yr, 1.3, tolerance = 1e-9)
  # Total cropland carbon mass is conserved: density * total area == sum of the
  # per-cell density * cell area over the grid.
  grid <- .ci_single(
    resolution = "grid",
    data = .ci_two_cell_data()
  )
  grid_crop <- dplyr::filter(grid, land_use == "cropland")
  grid_mass <- sum(grid_crop$c_input_mgc_ha_yr * c(90, 10))
  testthat::expect_equal(
    crop$c_input_mgc_ha_yr * 100,
    grid_mass,
    tolerance = 1e-9
  )
  # Humification fraction is carbon-mass-weighted (mass = density * area):
  # masses 90 and 40, so (0.20*90 + 0.10*40)/130 = 22/130, not mean 0.15.
  testthat::expect_equal(crop$humified_fraction, 22 / 130, tolerance = 1e-9)
})

test_that("polity grassland density uses its land-use area", {
  pol <- .ci_single(
    resolution = "polity",
    data = .ci_two_cell_data()
  )
  grass <- dplyr::filter(pol, .data$land_use == "grassland")

  testthat::expect_equal(
    grass$c_input_mgc_ha_yr,
    (4 * 90 + 2 * 10) / 100,
    tolerance = 1e-9
  )
  testthat::expect_false(isTRUE(all.equal(grass$c_input_mgc_ha_yr, 3)))
})

test_that("example = TRUE returns the documented schema", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::build_carbon_inputs(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c(
      "lon",
      "lat",
      "polity_code",
      "year",
      "land_use",
      "c_input_mgc_ha_yr",
      "humified_fraction",
      "method_c_input"
    )
  )
  testthat::expect_true(all(
    out$land_use %in% c("cropland", "grassland", "natural")
  ))
})

# ---- density basis: which area weights the per-crop densities ----------------

.db_cropland <- function(with_area = TRUE) {
  x <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_prod_code = c("15", "27"),
    year = 2010L,
    total_c_input_mgc_ha_yr = c(3.25, 2.75),
    humified_fraction = c(0.2, 0.1),
    method_c_input = "humified_weighted"
  )
  if (with_area) {
    x$crop_area_ha <- c(100, 300)
  }
  x
}

.db_static_area <- function() {
  tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_prod_code = c("15", "27"),
    crop_area_ha = c(300, 100)
  )
}

testthat::test_that("the static basis ignores the layer's own area", {
  # The per-crop layer now carries crop_area_ha; under the default basis it
  # must be dropped before the join, not suffixed into a second column.
  with <- whep:::.ci_cropland_class(
    .db_cropland(TRUE),
    .db_static_area(),
    basis = "static"
  )
  without <- whep:::.ci_cropland_class(
    .db_cropland(FALSE),
    .db_static_area(),
    basis = "static"
  )
  testthat::expect_identical(with, without)
  testthat::expect_equal(
    with$c_input_mgc_ha_yr,
    (3.25 * 300 + 2.75 * 100) / 400
  )
  testthat::expect_identical(with$method_area_basis, "static")
})

testthat::test_that("the renormalised basis weights by the layer's area", {
  out <- whep:::.ci_cropland_class(
    .db_cropland(TRUE),
    crop_area = NULL,
    basis = "renormalised"
  )
  testthat::expect_equal(
    out$c_input_mgc_ha_yr,
    (3.25 * 100 + 2.75 * 300) / 400
  )
  testthat::expect_equal(out$class_area_ha, 400)
  testthat::expect_identical(out$method_area_basis, "renormalised")
  # Mass-weighted humification follows the same weights.
  mass <- c(3.25 * 100, 2.75 * 300)
  testthat::expect_equal(
    out$humified_fraction,
    sum(c(0.2, 0.1) * mass) / sum(mass)
  )
})

testthat::test_that("the renormalised basis refuses a layer without an area", {
  testthat::expect_error(
    whep:::.ci_cropland_class(
      .db_cropland(FALSE),
      crop_area = NULL,
      basis = "renormalised"
    ),
    "crop_area_ha"
  )
})

testthat::test_that("density_basis is validated and threaded from the builder", {
  testthat::expect_error(
    whep::build_carbon_inputs(density_basis = "faostat", example = TRUE),
    class = "rlang_error"
  )
  # The per-crop fixture carries the area the renormalised basis needs.
  testthat::expect_true(
    "crop_area_ha" %in% names(whep::build_soil_carbon_inputs(example = TRUE))
  )
  out <- .ci_single(
    data = list(
      cropland = .db_cropland(TRUE),
      grass_natural = tibble::tibble(
        lon = 0.25,
        lat = 0.25,
        area_code = 1L,
        year = 2010L,
        land_use = "natural",
        c_input_mgc_ha_yr = 1,
        humified_fraction = 0.3,
        method_c_input = "lpjml_npp"
      )
    ),
    density_basis = "renormalised"
  )
  crop <- out[out$land_use == "cropland", ]
  testthat::expect_equal(
    crop$c_input_mgc_ha_yr,
    (3.25 * 100 + 2.75 * 300) / 400
  )
  testthat::expect_identical(crop$method_area_basis, "renormalised")
  testthat::expect_true(is.na(out$method_area_basis[out$land_use == "natural"]))
  # And the polity roll-up keeps the stamp.
  pol <- .ci_single(
    resolution = "polity",
    data = list(
      cropland = .db_cropland(TRUE),
      grass_natural = tibble::tibble(
        lon = 0.25,
        lat = 0.25,
        area_code = 1L,
        year = 2010L,
        land_use = "natural",
        c_input_mgc_ha_yr = 1,
        humified_fraction = 0.3,
        method_c_input = "lpjml_npp"
      )
    ),
    density_basis = "renormalised"
  )
  testthat::expect_identical(
    pol$method_area_basis[pol$land_use == "cropland"],
    "renormalised"
  )
})

# -- An unknown crop C:N inside a class (#1123) -------------------------------

# Two crops in one cell, the second with no input C:N of its own. The class
# carbon masses are 3.25 x 100 and 2.75 x 300, so crop 15 carries 325 of the
# 1150 Mg C the class receives.
.ci_cn_cropland <- function(cn = c(30, NA)) {
  x <- .db_cropland(TRUE)
  x$input_cn <- cn
  x
}

testthat::test_that("one unknown crop C:N no longer voids the whole class", {
  out <- whep:::.ci_cropland_class(
    .ci_cn_cropland(),
    crop_area = NULL,
    basis = "renormalised"
  )
  # Formed from the crop that HAS a ratio, together with the carbon that
  # matched it -- the rule `.sci_sum_components()` applies one level down.
  testthat::expect_equal(out$input_cn, 30)
  testthat::expect_identical(out$method_input_cn, "known_crops")
})

testthat::test_that("both known crops weight the class C:N by carbon", {
  out <- whep:::.ci_cropland_class(
    .ci_cn_cropland(c(30, 10)),
    crop_area = NULL,
    basis = "renormalised"
  )
  mass <- c(3.25 * 100, 2.75 * 300)
  testthat::expect_equal(out$input_cn, sum(c(30, 10) * mass) / sum(mass))
})

testthat::test_that("method_input_cn = 'require_all' voids the class", {
  out <- whep:::.ci_cropland_class(
    .ci_cn_cropland(),
    crop_area = NULL,
    basis = "renormalised",
    method_input_cn = "require_all"
  )
  testthat::expect_true(is.na(out$input_cn))
  testthat::expect_identical(out$method_input_cn, "require_all")
})

testthat::test_that("a class with no known crop C:N stays unknown", {
  out <- whep:::.ci_cropland_class(
    .ci_cn_cropland(c(NA, NA)),
    crop_area = NULL,
    basis = "renormalised"
  )
  testthat::expect_true(is.na(out$input_cn))
})

testthat::test_that("method_input_cn is validated and reaches the output", {
  testthat::expect_error(
    whep::build_carbon_inputs(method_input_cn = "class_mean", example = TRUE),
    class = "rlang_error"
  )
  out <- .ci_single(data = .ci_test_data())
  testthat::expect_true("method_input_cn" %in% names(out))
  testthat::expect_identical(
    unique(out$method_input_cn[out$land_use == "cropland"]),
    "known_crops"
  )
  # Grassland and natural are not collapsed from crops, so they carry none.
  testthat::expect_true(all(is.na(out$method_input_cn[
    out$land_use != "cropland"
  ])))
})

testthat::test_that("method_input_cn survives the polity resolution", {
  pol <- .ci_single(resolution = "polity", data = .ci_test_data())
  testthat::expect_identical(
    pol$method_input_cn[pol$land_use == "cropland"],
    "known_crops"
  )
})

# -- Yield-weighted rainfed/irrigated split (issue #1233) ---------------------

# Fixtures in helper_regime_split.R. The crop rows and their identity key.
.rs_key <- c("lon", "lat", "polity_code", "item_prod_code", "year")
.rs_comp <- c(
  "residue_c_mgc_ha_yr",
  "root_c_mgc_ha_yr",
  "weed_c_mgc_ha_yr",
  "manure_c_mgc_ha_yr",
  "total_c_input_mgc_ha_yr"
)

.rs_pol_data <- function(data = .rs_carbon_data()) {
  purrr::map(data, \(x) whep:::.cb_to_polity_only(x, allow_static = TRUE))
}

.rs_context <- function(data = .rs_carbon_data(), regime = "yield_split") {
  whep:::.ci_regime_context(
    .rs_pol_data(data),
    years = NULL,
    whep:::.ci_group_config(list(regime = regime))
  )
}

# The per-crop parts, before the collapse to classes.
.rs_parts <- function(data = .rs_carbon_data(), regime = "yield_split") {
  data <- .rs_pol_data(data)
  suppressMessages(whep:::.ci_split_into_groups(
    data$cropland,
    data$crop_regime_share,
    .rs_context(data, regime)
  )) |>
    dplyr::mutate(irrigated = stringr::str_detect(.data$land_use, "irrig"))
}

.rs_unsplit_mass <- function(cropland = .rs_cropland()) {
  whep:::.cb_to_polity_only(cropland) |>
    dplyr::mutate(
      dplyr::across(dplyr::all_of(.rs_comp), \(v) v * .data$crop_area_ha)
    ) |>
    dplyr::select(dplyr::all_of(c(.rs_key, .rs_comp)))
}

.rs_part_mass <- function(parts) {
  parts |>
    dplyr::mutate(
      dplyr::across(dplyr::all_of(.rs_comp), \(v) v * .data$crop_area_ha)
    ) |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(.rs_comp), sum),
      .by = dplyr::all_of(.rs_key)
    )
}

.rs_rel_diff <- function(a, b) {
  max(abs(a - b) / pmax(abs(b), .Machine$double.xmin))
}

testthat::test_that("each regime part keeps the cell-crop's production", {
  data <- .rs_pol_data(.rs_carbon_data())
  items <- suppressMessages(whep:::.ci_regime_items(
    data$cropland,
    data$crop_regime_share,
    .rs_context(data)
  ))
  split <- items[items$method_regime_split == "yield_ratio", ]
  testthat::expect_identical(nrow(split), 3L)
  part_production <- split$crop_area_ha *
    ((1 - split$irrigated_share) *
      split$yield_rainfed +
      split$irrigated_share * split$yield_irrigated)
  testthat::expect_lt(
    .rs_rel_diff(part_production, split$crop_area_ha * split$yield_mean),
    1e-12
  )
  testthat::expect_true(all(split$yield_irrigated > split$yield_rainfed))
})

testthat::test_that("with the irrigation terms neutral, residue and root C and N summed over parts equal the unsplit crop", {
  .rs_neutral_irrigation()
  data <- .rs_carbon_data()
  data$cropland <- .rs_cropland_with_n()
  parts <- .rs_parts(data)
  comp <- c(.rs_comp, "residue_n_mgn_ha_yr", "root_n_mgn_ha_yr")
  mass <- function(x) {
    x |>
      dplyr::mutate(
        dplyr::across(dplyr::all_of(comp), \(v) v * .data$crop_area_ha)
      ) |>
      dplyr::summarise(
        dplyr::across(dplyr::all_of(comp), sum),
        .by = dplyr::all_of(.rs_key)
      )
  }
  back <- mass(parts) |>
    dplyr::inner_join(
      mass(whep:::.cb_to_polity_only(data$cropland)),
      by = .rs_key,
      suffix = c("", "_unsplit"),
      relationship = "one-to-one"
    )
  testthat::expect_identical(nrow(back), nrow(.rs_cropland()))
  # The root cap does not bind on these yields: the model is affine in
  # yield there, and the parts keep the crop's production.
  for (col in comp) {
    testthat::expect_lt(
      .rs_rel_diff(back[[col]], back[[paste0(col, "_unsplit")]]),
      1e-10
    )
  }
  # Not vacuous: the irrigated wheat hectare carries more residue carbon than
  # the crop's mean hectare, the rainfed one less.
  wheat <- dplyr::filter(parts, .data$lon == 0.25, .data$item_prod_code == "15")
  testthat::expect_gt(wheat$residue_c_mgc_ha_yr[wheat$irrigated], 1.2)
  testthat::expect_lt(wheat$residue_c_mgc_ha_yr[!wheat$irrigated], 1.2)
})

testthat::test_that("the affine residue rule gives the irrigated part less than proportional scaling", {
  .rs_neutral_irrigation()
  data <- .rs_pol_data(.rs_carbon_data())
  items <- suppressMessages(whep:::.ci_regime_items(
    data$cropland,
    data$crop_regime_share,
    .rs_context(data)
  ))
  items <- items[items$method_regime_split == "yield_ratio", ]
  parts <- .rs_parts(data)
  irrigated <- parts[parts$irrigated, ] |>
    dplyr::inner_join(
      dplyr::select(
        items,
        dplyr::all_of(.rs_key),
        "yield_mean",
        "yield_irrigated",
        residue_crop = "residue_c_mgc_ha_yr",
        root_crop = "root_c_mgc_ha_yr"
      ),
      by = .rs_key
    )
  testthat::expect_identical(nrow(irrigated), 3L)
  proportional <- irrigated$yield_irrigated / irrigated$yield_mean
  # Both residue terms rise with yield from a positive intercept, so an
  # above-mean hectare carries more than the crop's mean but less than its
  # yield share would give it.
  testthat::expect_true(all(
    irrigated$residue_c_mgc_ha_yr < irrigated$residue_crop * proportional
  ))
  testthat::expect_true(all(
    irrigated$residue_c_mgc_ha_yr > irrigated$residue_crop
  ))
  testthat::expect_true(all(
    irrigated$root_c_mgc_ha_yr < irrigated$root_crop * proportional
  ))
  # Weed and manure carbon are spread by area: the same density on both parts.
  for (col in c("weed_c_mgc_ha_yr", "manure_c_mgc_ha_yr")) {
    by_crop <- parts |>
      dplyr::summarise(
        spread = diff(range(.data[[col]])),
        .by = dplyr::all_of(.rs_key)
      )
    testthat::expect_true(all(by_crop$spread == 0))
  }
})

# One maize cell, half irrigated, R = 1.5, national yield 6 t/ha.
.rs_maize_data <- function() {
  data <- .rs_carbon_data()
  data$cropland <- .rs_cropland_with_n()[1, ] |>
    dplyr::mutate(
      lon = 1.25,
      item_prod_code = "56",
      crop_area_ha = 20
    )
  data$crop_regime_share <- tibble::tibble(
    lon = 1.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = 56L,
    year = 2010L,
    irrigated_share = 0.5
  )
  data$regime_ratio <- dplyr::select(
    data$crop_regime_share,
    dplyr::all_of(.rs_key)
  ) |>
    dplyr::mutate(ratio_unbounded = 1.5)
  data
}

testthat::test_that("irrigated maize carbon carries the model's irrigation terms, worked by hand", {
  data <- .rs_maize_data()
  parts <- .rs_parts(data)
  crop <- data$cropland
  mean <- .rs_maize_by_hand(6)
  rainfed <- .rs_maize_by_hand(4.8)
  irrigated <- .rs_maize_by_hand(7.2, residue_factor = 0.9, rs_factor = 0.85)
  rf <- parts[!parts$irrigated, ]
  ir <- parts[parts$irrigated, ]
  testthat::expect_equal(rf$crop_area_ha, 10)
  testthat::expect_equal(ir$crop_area_ha, 10)
  testthat::expect_equal(
    c(rf$residue_c_mgc_ha_yr, ir$residue_c_mgc_ha_yr),
    crop$residue_c_mgc_ha_yr *
      c(rainfed$residue, irrigated$residue) /
      mean$residue,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    c(rf$root_c_mgc_ha_yr, ir$root_c_mgc_ha_yr),
    crop$root_c_mgc_ha_yr * c(rainfed$root, irrigated$root) / mean$root,
    tolerance = 1e-12
  )
  # Nitrogen follows the same dry matter.
  testthat::expect_equal(
    ir$residue_n_mgn_ha_yr / crop$residue_n_mgn_ha_yr,
    ir$residue_c_mgc_ha_yr / crop$residue_c_mgc_ha_yr,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    ir$root_n_mgn_ha_yr / crop$root_n_mgn_ha_yr,
    ir$root_c_mgc_ha_yr / crop$root_c_mgc_ha_yr,
    tolerance = 1e-12
  )
  # The irrigation terms take residue and root off irrigated land: the crop's
  # residue and root carbon fall against the unsplit crop.
  testthat::expect_lt(
    sum(parts$residue_c_mgc_ha_yr * parts$crop_area_ha),
    crop$residue_c_mgc_ha_yr * crop$crop_area_ha
  )
  testthat::expect_identical(
    c(rf$method_residue_regime, ir$method_residue_regime),
    c("part_yield", "part_yield_irrigation_terms")
  )
})

testthat::test_that("each part's input C:N comes from its own residue and root C and N", {
  data <- .rs_maize_data()
  parts <- .rs_parts(data)
  crop <- data$cropland
  # The carbon that carries a nitrogen is every component's but the weed's.
  c_with_n <- function(x) {
    x$residue_c_mgc_ha_yr + x$root_c_mgc_ha_yr + x$manure_c_mgc_ha_yr
  }
  n <- function(x) {
    x$residue_n_mgn_ha_yr + x$root_n_mgn_ha_yr + crop$manure_c_mgc_ha_yr / 12
  }
  testthat::expect_equal(
    parts$input_cn,
    c_with_n(parts) / n(parts),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    parts$input_n_mgn_ha_yr,
    n(parts),
    tolerance = 1e-12
  )
  # Not vacuous: the two parts' ratios differ from each other and from the
  # crop's.
  testthat::expect_gt(abs(diff(parts$input_cn)), 1e-6)
  testthat::expect_true(all(abs(parts$input_cn - crop$input_cn) > 1e-6))
  testthat::expect_true(all(parts$method_regime_cn == "part_input_cn"))
  # A layer that does not carry the components' nitrogen keeps the crop's
  # ratio on both parts, and says so.
  data$cropland <- dplyr::select(
    data$cropland,
    -"residue_n_mgn_ha_yr",
    -"root_n_mgn_ha_yr",
    -"input_n_mgn_ha_yr"
  )
  bare <- .rs_parts(data)
  testthat::expect_identical(bare$input_cn, rep(crop$input_cn, 2))
  testthat::expect_true(all(bare$method_regime_cn == "crop_input_cn"))
})

testthat::test_that("each part's humified fraction follows its own mix", {
  h <- whep:::.sci_humification_lookup(whep::residue_humification)
  parts <- .rs_parts()
  parts_sum <- parts$residue_c_mgc_ha_yr +
    parts$root_c_mgc_ha_yr +
    parts$weed_c_mgc_ha_yr +
    parts$manure_c_mgc_ha_yr
  own_mix <- (parts$residue_c_mgc_ha_yr *
    h$crop_residue +
    parts$root_c_mgc_ha_yr * h$root +
    parts$weed_c_mgc_ha_yr * h$weed +
    parts$manure_c_mgc_ha_yr * h$manure) /
    parts_sum
  testthat::expect_lt(.rs_rel_diff(parts$humified_fraction, own_mix), 1e-12)
  # The part's total is the sum of its four components.
  testthat::expect_lt(
    .rs_rel_diff(parts$total_c_input_mgc_ha_yr, parts_sum),
    1e-12
  )
  # This layer carries no component nitrogen, so each part keeps its crop's
  # input C:N (a layer that does is tested above).
  crop <- .rs_cropland()
  at <- match(
    paste(parts$lon, parts$item_prod_code),
    paste(crop$lon, crop$item_prod_code)
  )
  testthat::expect_identical(parts$input_cn, crop$input_cn[at])
})

# The split rule of each crop row, one row per crop.
.rs_rules <- function(parts) {
  parts |>
    dplyr::distinct(
      .data$lon,
      .data$item_prod_code,
      .data$method_regime_split
    ) |>
    dplyr::arrange(.data$lon, .data$item_prod_code)
}

# Both parts of a crop carry the crop's own densities.
.rs_expect_equal_densities <- function(parts, lon, item) {
  crop <- parts[parts$lon == lon & parts$item_prod_code == item, ]
  unsplit <- .rs_cropland()
  unsplit <- unsplit[unsplit$lon == lon & unsplit$item_prod_code == item, ]
  testthat::expect_gt(nrow(crop), 0L)
  for (col in c(.rs_comp, "humified_fraction")) {
    testthat::expect_identical(crop[[col]], rep(unsplit[[col]], nrow(crop)))
  }
}

testthat::test_that("every crop row's split rule is stamped", {
  parts <- .rs_parts()
  rules <- .rs_rules(parts)
  testthat::expect_identical(
    rules$method_regime_split,
    # Ordered by cell, then by the item code as text.
    c(
      "yield_ratio", # wheat 15, s = 0.25
      "trivial_irrigated_only", # olives 260, s = 1
      "no_regime_share", # barley 44, no share row
      "trivial_rainfed_only", # maize 56, s = 0
      "yield_ratio", # wheat 15, s = 0.6
      "yield_ratio" # rice 27, s = 0.9
    )
  )
  # s = 0 and s = 1 keep one part. The wholly rainfed maize keeps the crop's
  # own densities. The wholly irrigated olives are re-evaluated at their mean
  # yield with the irrigation terms, which here change nothing: crop group
  # "Other" has no residue response, and at 2 t/ha the olive root sits on its
  # cap of three times the root:shoot ratio, which the irrigated root:shoot
  # factor does not move.
  testthat::expect_identical(sum(parts$item_prod_code == "56"), 1L)
  testthat::expect_false(any(parts$irrigated[parts$item_prod_code == "56"]))
  testthat::expect_identical(sum(parts$item_prod_code == "260"), 1L)
  testthat::expect_true(all(parts$irrigated[parts$item_prod_code == "260"]))
  .rs_expect_equal_densities(parts, 0.25, "56")
  .rs_expect_equal_densities(parts, 0.25, "44")
  .rs_expect_equal_densities(parts, 0.25, "260")
  # How each part's residue and root were set.
  stamps <- parts |>
    dplyr::distinct(
      .data$lon,
      .data$item_prod_code,
      .data$irrigated,
      .data$method_residue_regime
    ) |>
    dplyr::arrange(.data$lon, .data$item_prod_code, .data$irrigated)
  testthat::expect_identical(
    stamps$method_residue_regime,
    c(
      "part_yield", # wheat 15 rainfed
      "part_yield_irrigation_terms", # wheat 15 irrigated
      "part_yield_irrigation_terms", # olives 260, wholly irrigated
      "crop_density", # barley 44, no share row
      "part_yield", # maize 56, wholly rainfed
      "part_yield", # wheat 15 rainfed
      "part_yield_irrigation_terms", # wheat 15 irrigated
      "part_yield", # rice 27 rainfed
      "part_yield_irrigation_terms" # rice 27 irrigated
    )
  )
})

testthat::test_that("R = 1 with the irrigation terms neutral leaves the densities equal", {
  .rs_neutral_irrigation()
  parts <- .rs_parts(.rs_carbon_data(.rs_ratio(1)))
  testthat::expect_identical(
    unique(parts$method_regime_split[parts$item_prod_code == "15"]),
    "yield_ratio"
  )
  .rs_expect_equal_densities(parts, 0.25, "15")
  .rs_expect_equal_densities(parts, 0.75, "27")
  .rs_expect_equal_densities(parts, 0.25, "260")
})

testthat::test_that("R = 1 with the irrigation terms on lowers only the irrigated part", {
  parts <- .rs_parts(.rs_carbon_data(.rs_ratio(1)))
  wheat <- parts[parts$lon == 0.25 & parts$item_prod_code == "15", ]
  crop <- .rs_cropland()[1, ]
  # The rainfed part is the crop at its own yield.
  rf <- wheat[!wheat$irrigated, ]
  testthat::expect_identical(rf$residue_c_mgc_ha_yr, crop$residue_c_mgc_ha_yr)
  testthat::expect_identical(rf$root_c_mgc_ha_yr, crop$root_c_mgc_ha_yr)
  # Wheat residue does not respond to irrigation in the model; its root does.
  ir <- wheat[wheat$irrigated, ]
  testthat::expect_equal(
    ir$residue_c_mgc_ha_yr,
    crop$residue_c_mgc_ha_yr,
    tolerance = 1e-12
  )
  testthat::expect_lt(ir$root_c_mgc_ha_yr, crop$root_c_mgc_ha_yr)
})

testthat::test_that("a missing ratio keeps equal densities, stamped", {
  data <- .rs_carbon_data(.rs_ratio()[-1, ]) # no ratio for wheat at 0.25
  parts <- .rs_parts(data)
  wheat <- parts[parts$lon == 0.25 & parts$item_prod_code == "15", ]
  testthat::expect_identical(unique(wheat$method_regime_split), "no_ratio")
  testthat::expect_identical(
    unique(wheat$method_residue_regime),
    "crop_density"
  )
  testthat::expect_identical(nrow(wheat), 2L)
  .rs_expect_equal_densities(parts, 0.25, "15")
  # The other crops are still split by yield.
  testthat::expect_identical(
    unique(parts$method_regime_split[parts$lon == 0.75]),
    "yield_ratio"
  )
})

testthat::test_that("a zero or missing production keeps equal densities", {
  data <- .rs_carbon_data()
  # Rice has no production at all, wheat a zero production in 2010.
  data$regime_production <- data$regime_production |>
    dplyr::filter(.data$item_prod_code != 27L) |>
    dplyr::mutate(
      value = dplyr::if_else(
        .data$item_prod_code == 15L &
          .data$year == 2010L &
          .data$area_code == 203L &
          .data$unit == "tonnes",
        0,
        .data$value
      )
    )
  parts <- .rs_parts(data)
  rules <- .rs_rules(parts)
  testthat::expect_identical(
    rules$method_regime_split[rules$item_prod_code %in% c("15", "27")],
    rep("area_no_production", 3)
  )
  .rs_expect_equal_densities(parts, 0.25, "15")
  .rs_expect_equal_densities(parts, 0.75, "15")
  .rs_expect_equal_densities(parts, 0.75, "27")
})

testthat::test_that("a layer without residue and root densities is stamped", {
  data <- .rs_carbon_data()
  data$cropland <- dplyr::select(
    data$cropland,
    -"residue_c_mgc_ha_yr",
    -"root_c_mgc_ha_yr"
  )
  parts <- .rs_parts(data)
  testthat::expect_setequal(
    parts$method_regime_split,
    c("area_no_components", "no_regime_share")
  )
  at <- match(
    paste(parts$lon, parts$item_prod_code),
    paste(data$cropland$lon, data$cropland$item_prod_code)
  )
  testthat::expect_identical(
    parts$total_c_input_mgc_ha_yr,
    data$cropland$total_c_input_mgc_ha_yr[at]
  )
})

testthat::test_that("area_split keeps equal densities and reads no ratio", {
  testthat::local_mocked_bindings(
    build_regime_yield_ratio = function(...) rlang::abort("no ratio needed"),
    get_primary_production = function(...) rlang::abort("no yield needed"),
    .package = "whep"
  )
  data <- .rs_carbon_data()
  data$regime_ratio <- NULL
  data$regime_production <- NULL
  parts <- .rs_parts(data, regime = "area_split")
  testthat::expect_setequal(
    parts$method_regime_split,
    c("area_split", "no_regime_share")
  )
  testthat::expect_identical(
    unique(parts$method_residue_regime),
    "crop_density"
  )
  for (item in c("15", "27")) {
    .rs_expect_equal_densities(parts, 0.75, item)
  }
  .rs_expect_equal_densities(parts, 0.25, "260")
})

testthat::test_that("crop_groups$regime is validated", {
  testthat::expect_identical(
    whep:::.ci_group_config()$regime,
    "yield_split"
  )
  testthat::expect_identical(
    whep:::.ci_group_config(list(regime = "area_split"))$regime,
    "area_split"
  )
  testthat::expect_error(
    whep:::.ci_group_config(list(regime = "tiled")),
    "crop_groups"
  )
})

testthat::test_that("the split rule survives the collapse to classes", {
  testthat::skip_if_not_installed("pointblank")
  data <- .rs_carbon_data()
  out <- suppressMessages(whep::build_carbon_inputs(data = data))
  crops <- out[whep:::.soc_is_cropland(out$land_use), ]
  rf <- crops[
    crops$lon == 0.25 & crops$land_use == "cropland_rainfed_herbaceous",
  ]
  testthat::expect_identical(
    rf$method_regime_split,
    "no_regime_share|trivial_rainfed_only|yield_ratio"
  )
  # Its carbon-mass share that was yield-split is the wheat part's.
  parts <- .rs_parts(data)
  members <- parts[
    parts$lon == 0.25 & parts$land_use == "cropland_rainfed_herbaceous",
  ]
  mass <- members$total_c_input_mgc_ha_yr * members$crop_area_ha
  testthat::expect_equal(
    rf$yield_split_c_share,
    sum(mass[members$method_regime_split == "yield_ratio"]) / sum(mass),
    tolerance = 1e-12
  )
  testthat::expect_true(all(crops$method_regime_cn == "crop_input_cn"))
  pointblank::expect_col_vals_between(crops, "yield_split_c_share", 0, 1)
  # The class's residue rules are the union of its parts'.
  testthat::expect_identical(
    rf$method_residue_regime,
    "crop_density|part_yield"
  )
  testthat::expect_true(all(crops$method_regime == "yield_split"))
  # Grassland and natural are not split from crops.
  other <- out[!whep:::.soc_is_cropland(out$land_use), ]
  testthat::expect_true(all(is.na(other$method_regime_split)))
  testthat::expect_true(all(is.na(other$yield_split_c_share)))
  testthat::expect_true(all(is.na(other$method_regime_cn)))
  testthat::expect_true(all(is.na(other$method_residue_regime)))
  testthat::expect_true(all(is.na(other$method_regime)))
  # The polity roll-up unions the rules and carbon-weights the share.
  pol <- suppressMessages(
    whep::build_carbon_inputs(resolution = "polity", data = data)
  )
  herb <- pol[pol$land_use == "cropland_rainfed_herbaceous", ]
  testthat::expect_identical(
    herb$method_regime_split,
    "no_regime_share|trivial_rainfed_only|yield_ratio"
  )
  grid_herb <- crops[crops$land_use == "cropland_rainfed_herbaceous", ]
  w <- grid_herb$c_input_mgc_ha_yr * grid_herb$group_area_ha
  testthat::expect_equal(
    herb$yield_split_c_share,
    sum(grid_herb$yield_split_c_share * w) / sum(w),
    tolerance = 1e-12
  )
  testthat::expect_identical(herb$method_regime_cn, "crop_input_cn")
  testthat::expect_identical(
    herb$method_residue_regime,
    "crop_density|part_yield"
  )
  testthat::expect_identical(herb$method_regime, "yield_split")
})

testthat::test_that("with the irrigation terms neutral, class carbon mass is the unsplit crop mass", {
  .rs_neutral_irrigation()
  out <- suppressMessages(whep::build_carbon_inputs(data = .rs_carbon_data()))
  crops <- out[whep:::.soc_is_cropland(out$land_use), ]
  testthat::expect_lt(
    .rs_rel_diff(
      sum(crops$c_input_mgc_ha_yr * crops$group_area_ha),
      sum(.rs_unsplit_mass()$total_c_input_mgc_ha_yr)
    ),
    1e-10
  )
})

testthat::test_that("with the irrigation terms on, the class carbon lost is lost on irrigated land", {
  out <- suppressMessages(whep::build_carbon_inputs(data = .rs_carbon_data()))
  crops <- out[whep:::.soc_is_cropland(out$land_use), ]
  mass <- crops$c_input_mgc_ha_yr * crops$group_area_ha
  irrigated <- stringr::str_detect(crops$land_use, "irrig")
  unsplit <- sum(.rs_unsplit_mass()$total_c_input_mgc_ha_yr)
  testthat::expect_lt(sum(mass), unsplit)
  # The rainfed groups carry at least what an equal-yield split gives them:
  # the irrigation terms act on irrigated parts only.
  .rs_neutral_irrigation()
  neutral <- suppressMessages(
    whep::build_carbon_inputs(data = .rs_carbon_data())
  )
  neutral <- neutral[whep:::.soc_is_cropland(neutral$land_use), ]
  testthat::expect_identical(
    neutral$c_input_mgc_ha_yr[!stringr::str_detect(neutral$land_use, "irrig")],
    crops$c_input_mgc_ha_yr[!irrigated]
  )
  # Every irrigated herbaceous class loses root carbon to the irrigated
  # root:shoot factor; the olive class is unchanged, its root on the cap.
  herbaceous <- crops$land_use == "cropland_irrigated_herbaceous"
  testthat::expect_identical(sum(herbaceous), 2L)
  testthat::expect_true(all(
    crops$c_input_mgc_ha_yr[herbaceous] < neutral$c_input_mgc_ha_yr[herbaceous]
  ))
  testthat::expect_identical(
    crops$c_input_mgc_ha_yr[irrigated & !herbaceous],
    neutral$c_input_mgc_ha_yr[irrigated & !herbaceous]
  )
})

# -- Golden: the pre-split output where the split cannot move a number --------

# Written from the same fixtures by whep main b1da02e4, before the yield split
# existed (see helper_regime_split.R). The added stamp columns are checked
# separately; every column the old output had must be bit-identical. Where a
# part is re-evaluated (R = 1), the irrigation terms are switched off, as
# the old output had none.
.rs_golden <- function() {
  readRDS(testthat::test_path("fixtures", "carbon_inputs_regime_golden.rds"))
}

.rs_expect_golden <- function(out, golden) {
  golden <- whep:::.cb_to_polity_only(golden) |>
    dplyr::select(
      -dplyr::any_of(c(
        "polity_area_code",
        "reporting_polity_code",
        "reporting_polity_name",
        "reporting_polity_has_geometry"
      ))
    )
  testthat::expect_true(all(names(golden) %in% names(out)))
  testthat::expect_identical(out[names(golden)], golden)
}

testthat::test_that("R = 1 everywhere with the irrigation terms neutral reproduces the pre-split output", {
  .rs_neutral_irrigation()
  golden <- .rs_golden()
  data <- .rs_carbon_data(.rs_ratio(1))
  for (resolution in c("grid", "polity")) {
    out <- suppressMessages(
      whep::build_carbon_inputs(resolution = resolution, data = data)
    )
    .rs_expect_golden(out, golden[[paste0("grouped_", resolution)]])
  }
})

testthat::test_that("irrigation = none reproduces the pre-split output", {
  golden <- .rs_golden()
  data <- .rs_carbon_data()
  data$crop_regime_share <- NULL
  for (resolution in c("grid", "polity")) {
    out <- suppressMessages(whep::build_carbon_inputs(
      resolution = resolution,
      data = data,
      crop_groups = list(irrigation = "none")
    ))
    .rs_expect_golden(out, golden[[paste0("irrigation_none_", resolution)]])
    crops <- out[whep:::.soc_is_cropland(out$land_use), ]
    testthat::expect_identical(
      unique(crops$method_regime_split),
      "no_regime_share"
    )
    testthat::expect_identical(unique(crops$yield_split_c_share), 0)
  }
})

testthat::test_that("the single cropland class reproduces the pre-split output", {
  testthat::skip_if_not_installed("pointblank")
  golden <- .rs_golden()
  for (resolution in c("grid", "polity")) {
    out <- whep::build_carbon_inputs(
      resolution = resolution,
      data = .rs_carbon_data(),
      crop_groups = list(method = "none")
    )
    .rs_expect_golden(out, golden[[paste0("single_", resolution)]])
    pointblank::expect_col_exists(
      out,
      c("method_regime_split", "yield_split_c_share", "method_regime_cn")
    )
    testthat::expect_true(all(is.na(out$method_regime_split)))
    testthat::expect_true(all(is.na(out$yield_split_c_share)))
  }
})

testthat::test_that("area_split reproduces the pre-split output", {
  golden <- .rs_golden()
  for (resolution in c("grid", "polity")) {
    out <- suppressMessages(whep::build_carbon_inputs(
      resolution = resolution,
      data = .rs_carbon_data(),
      crop_groups = list(regime = "area_split")
    ))
    .rs_expect_golden(out, golden[[paste0("grouped_", resolution)]])
  }
})

# -- One ratio for both chains -----------------------------------------------

# The nitrogen chain's inputs for the same three split cell-crops: the same
# production (national yield times area), the same irrigated share and the
# same ratio table.
.rs_n_data <- function(ratio) {
  npp <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_prod_code, ~item_cbs_code, ~year,
    ~production_t, ~area_ha,
    0.25, 40.25, 203L, 15L, 2511L, 2010L, 160, 40,
    0.75, 40.25, 203L, 15L, 2511L, 2010L, 200, 50,
    0.75, 40.25, 203L, 27L, 2805L, 2010L, 125, 25
  )
  areas <- dplyr::mutate(
    npp,
    irrigated_ha = .data$area_ha * c(0.25, 0.6, 0.9),
    rainfed_ha = .data$area_ha - .data$irrigated_ha
  ) |>
    dplyr::select(
      "lon",
      "lat",
      "area_code",
      "item_prod_code",
      "year",
      "rainfed_ha",
      "irrigated_ha"
    )
  list(
    .npp_cache = npp,
    regime_areas = areas,
    regime_ratio = ratio,
    regime_production = .rs_production()
  )
}

testthat::test_that("the carbon and nitrogen chains apply the same bounded R", {
  # Wheat at 0.25 is pushed to R = 40, so the irrigated-yield ceiling binds
  # and the bounded ratio differs from the unbounded one.
  ratio <- .rs_ratio()
  ratio$ratio_unbounded[1] <- 40
  calls <- 0L
  shared <- whep:::.ryr_item_split
  testthat::local_mocked_bindings(
    .ryr_item_split = function(...) {
      calls <<- calls + 1L
      shared(...)
    },
    .package = "whep"
  )
  n_items <- whep:::.nb_regime_items(.rs_n_data(ratio)) |>
    whep:::.cb_to_polity_only()
  testthat::expect_identical(calls, 1L)
  data <- .rs_pol_data(.rs_carbon_data(ratio))
  c_items <- suppressMessages(whep:::.ci_regime_items(
    data$cropland,
    data$crop_regime_share,
    .rs_context(data)
  ))
  testthat::expect_identical(calls, 2L)
  both <- n_items |>
    dplyr::select(dplyr::all_of(.rs_key), n_ratio = "ratio") |>
    dplyr::inner_join(
      c_items |>
        dplyr::mutate(item_prod_code = as.integer(.data$item_prod_code)) |>
        dplyr::select(dplyr::all_of(.rs_key), c_ratio = "regime_ratio"),
      by = .rs_key
    )
  testthat::expect_identical(nrow(both), 3L)
  testthat::expect_identical(both$c_ratio, both$n_ratio)
  # The ratio applied is the bounded one, not the raw product.
  wheat <- both[both$lon == 0.25, ]
  testthat::expect_lt(wheat$c_ratio, 40)
  testthat::expect_gte(wheat$c_ratio, 1)
})

# -- One read of the ratio's inputs per build ---------------------------------

# A default build hands the collapse one year of the per-crop layer at a time,
# and each year builds its own regime yield ratio. These tests run that path
# on a fixture world with every reader it reaches mocked to serve the fixture
# and count its calls.

# Spain's crops in two cells, as SPAM2010 totals (one row per crop and
# technology): wheat, maize, olives (oil crops), barley and rice.
.rs_world_spam <- function() {
  tibble::tribble(
    ~iso3, ~spam_crop, ~technology, ~harvested_area_ha, ~production_t,
    "ESP", "whea", "I", 100, 500,
    "ESP", "whea", "R", 400, 1200,
    "ESP", "maiz", "I", 10, 60,
    "ESP", "maiz", "R", 10, 10,
    "ESP", "ooil", "I", 10, 30,
    "ESP", "ooil", "R", 10, 10,
    "ESP", "barl", "I", 50, 100,
    "ESP", "barl", "R", 150, 150,
    "ESP", "rice", "I", 10, 50,
    "ESP", "rice", "R", 10, 20
  )
}

.rs_world_fertilizer <- function() {
  tibble::tribble(
    ~`Area Code`, ~Year, ~Value,
    203L, 2009L, 1500,
    203L, 2010L, 1000
  ) |>
    dplyr::mutate(
      Element = "Agricultural Use",
      Item = "Nutrient nitrogen N (total)"
    )
}

.rs_world_cropland <- function() {
  tibble::tribble(
    ~area_code, ~year, ~cropland_ha,
    203L, 2009L, 1000,
    203L, 2010L, 1000
  )
}

# LPJmL crop yields of the fixture's two cells at the crop grain, with
# yields that differ by cell, crop and year so no two cell-crop-years share
# a ratio.
.rs_world_lpjml <- function(years) {
  crops <- c("temperate cereals", "maize", "rice", "others")
  tidyr::expand_grid(cell = 1:2, lpjml_crop = crops, year = years) |>
    dplyr::mutate(
      lon = c(0.25, 0.75)[.data$cell],
      lat = 40.25,
      yield_rainfed = 80 +
        10 * .data$cell +
        5 * match(.data$lpjml_crop, crops) +
        (.data$year - 2000L),
      yield_irrigated = .data$yield_rainfed *
        (1.4 + 0.05 * .data$cell + 0.01 * (.data$year - 2000L)),
      stand_frac_rainfed = 0.1,
      stand_frac_irrigated = 0.1,
      method_regime_yield = "lpjml_band_harvest"
    ) |>
    dplyr::select(
      "lon",
      "lat",
      "year",
      "lpjml_crop",
      "yield_rainfed",
      "yield_irrigated",
      "stand_frac_rainfed",
      "stand_frac_irrigated",
      "method_regime_yield"
    )
}

# The readers the ratio reaches when the build supplies none of its inputs
# but the production. Reaching the Linum and Hemp production or the LUH2
# back-cast, which this world has no use for, is an error.
.rs_counted_readers <- function(env = parent.frame()) {
  calls <- new.env(parent = emptyenv())
  count <- function(name) {
    assign(name, (calls[[name]] %||% 0L) + 1L, envir = calls)
  }
  testthat::local_mocked_bindings(
    .read_spam_country_totals = function(...) {
      count("spam")
      whep:::.ryr_spam_totals(.rs_world_spam())
    },
    whep_read_file = function(file_alias, ...) {
      count(file_alias)
      if (file_alias != "faostat-fertilizer-nutrients") {
        rlang::abort(paste("unexpected read of", file_alias))
      }
      .rs_world_fertilizer()
    },
    get_arable_permanent_land = function(years = NULL, ...) {
      count("cropland")
      .rs_world_cropland() |>
        dplyr::filter(.data$year %in% years)
    },
    .ryr_read_lpjml_window = function(run_dir) {
      count("window")
      .rs_world_lpjml(2000:2001)
    },
    .ryr_read_lpjml_grid = function(run_dir) {
      count("grid")
      tibble::tibble(lon = c(0.25, 0.75), lat = 40.25)
    },
    .lrg_crop_yield = function(years = NULL, ...) {
      count("lpjml_year")
      .rs_world_lpjml(years)
    },
    .package = "whep",
    .env = env
  )
  calls
}

# Serves the per-crop layer to the collapse one year at a time, the way the
# gridding loop does.
.rs_year_chunks <- function(layer, env = parent.frame()) {
  testthat::local_mocked_bindings(
    .sci_build = function(resolution, data, years, reduce = NULL, ...) {
      purrr::map(years, \(year) reduce(layer[layer$year == year, ])) |>
        dplyr::bind_rows()
    },
    .package = "whep",
    .env = env
  )
}

# The 2010 fixture and a 2009 with smaller crop areas and irrigated shares.
.rs_world_data <- function() {
  data <- .rs_carbon_data(ratio = NULL)
  data$cropland <- NULL
  data$crop_regime_share <- dplyr::bind_rows(
    dplyr::mutate(
      .rs_shares(),
      year = 2009L,
      irrigated_share = .data$irrigated_share * 0.8
    ),
    .rs_shares()
  )
  data
}

.rs_world_layer <- function() {
  dplyr::bind_rows(
    dplyr::mutate(
      .rs_cropland(),
      year = 2009L,
      crop_area_ha = .data$crop_area_ha * 0.9
    ),
    .rs_cropland()
  ) |>
    whep:::.cb_to_polity_only()
}

# Counts of the readers of a build, 0 for one never reached.
.rs_counts <- function(calls) {
  inputs <- c(
    "spam",
    "faostat-fertilizer-nutrients",
    "window",
    "grid",
    "lpjml_year",
    "cropland"
  )
  vapply(inputs, \(input) calls[[input]] %||% 0L, integer(1)) |>
    unname()
}

testthat::test_that("a build reads the ratio's year-invariant inputs once, not once per year", {
  calls <- .rs_counted_readers()
  .rs_year_chunks(.rs_world_layer())
  spy <- new.env(parent = emptyenv())
  spy$ratios <- list()
  item_split <- whep:::.ryr_item_split
  testthat::local_mocked_bindings(
    .ryr_item_split = function(...) {
      out <- item_split(...)
      spy$ratios[[length(spy$ratios) + 1L]] <- out
      out
    },
    .package = "whep"
  )
  data <- .rs_world_data()
  build <- function(years) {
    suppressMessages(whep::build_carbon_inputs(data = data, years = years))
  }
  # The cropland classes of a build, in key order. The grassland and natural
  # rows come from `data` whole, so a build per year repeats them.
  crops <- function(x) {
    x[whep:::.soc_is_cropland(x$land_use), ] |>
      dplyr::arrange(.data$lon, .data$lat, .data$year, .data$land_use)
  }
  # Both years in one build: the year-invariant readers once; the readers of
  # the year's own inputs, once per year.
  together <- build(2009:2010)
  testthat::expect_identical(.rs_counts(calls), c(1L, 1L, 1L, 1L, 2L, 2L))
  ratios_together <- spy$ratios
  # One build per year is the per-year reads of a build without a shared
  # cache: every input of the ratio is read for each year.
  rm(list = ls(calls), envir = calls)
  spy$ratios <- list()
  separate <- dplyr::bind_rows(build(2009L), build(2010L))
  testthat::expect_identical(.rs_counts(calls), c(2L, 2L, 2L, 2L, 2L, 2L))
  # Same ratios, cell-crop-year for cell-crop-year, and the same output.
  testthat::expect_length(ratios_together, 2L)
  testthat::expect_identical(ratios_together, spy$ratios)
  testthat::expect_identical(crops(together), crops(separate))
  # The numbers are the yield split's, not the fall-back's.
  rules <- unique(unlist(stringr::str_split(
    together$method_regime_split,
    stringr::fixed("|")
  )))
  testthat::expect_true("yield_ratio" %in% rules)
  testthat::expect_setequal(unique(together$year), 2009:2010)
})

testthat::test_that(".ci_collapse_class_dt matches .nb_method_stamp across 0..4 rules and zero weights", {
  joined <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~year, ~land_use,
    ~total_c_input_mgc_ha_yr, ~humified_fraction, ~input_cn, ~crop_area_ha,
    ~method_c_input, ~method_unspatialized, ~method_crop_weights,
    ~method_regime, ~method_regime_split, ~method_residue_regime,
    ~method_regime_cn, ~method_manure_placement,
    0.25, 0.25, "ARM-1991-2025", 2000L, "cropland_rainfed_herbaceous",
    2, 0.2, 20, 10, "m", "u", "w", "r", NA_character_, "", "a", "p",
    0.25, 0.25, "ARM-1991-2025", 2000L, "cropland_rainfed_herbaceous",
    4, 0.3, 40, 30, "m", "u", "w", "r", NA_character_, NA_character_, "a", "p",
    0.75, 0.25, "ARM-1991-2025", 2000L, "cropland_rainfed_herbaceous",
    1, 0.1, 10, 10, "m", "u", "w", "r", "yield_ratio", "x", "b", "p",
    0.75, 0.25, "ARM-1991-2025", 2000L, "cropland_rainfed_herbaceous",
    3, 0.3, 30, 10, "m", "u", "w", "r", "area_split", "z", "a", "p",
    0.75, 0.25, "ARM-1991-2025", 2000L, "cropland_rainfed_herbaceous",
    5, 0.5, 50, 10, "m", "u", "w", "r", "no_ratio", "y", "c", "p",
    1.25, 0.25, "ARM-1991-2025", 2000L, "cropland_rainfed_herbaceous",
    2, 0.2, 25, 0, "m", "u", "w", "r", "no_ratio", "y", "a", "p",
    1.25, 0.25, "ARM-1991-2025", 2000L, "cropland_rainfed_herbaceous",
    6, 0.4, 35, 0, "m", "u", "w", "r", "yield_ratio", "y", "b", "p"
  )
  out <- whep:::.ci_collapse_class_dt(joined, "renormalised", "known_crops")
  testthat::expect_identical(
    out$method_regime_split,
    c(
      NA_character_,
      "area_split|no_ratio|yield_ratio",
      "no_ratio|yield_ratio"
    )
  )
  testthat::expect_identical(
    out$method_residue_regime,
    c(NA_character_, "x|y|z", "y")
  )
  testthat::expect_identical(
    out$method_regime_cn,
    c("a", "a|b|c", "a|b")
  )
  testthat::expect_equal(out$c_input_mgc_ha_yr[3], 4)
  testthat::expect_equal(out$humified_fraction[3], 0.3)
  testthat::expect_equal(out$input_cn[3], 30)
  testthat::expect_equal(out$yield_split_c_share[3], 0.5)
})

testthat::test_that(".ci_regime_items handles integer columns and does not mutate caller data.table", {
  joined <- data.table::data.table(
    lon = 0.251,
    lat = 0.251,
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    year = 2000L,
    total_c_input_mgc_ha_yr = 3L,
    humified_fraction = 0.2,
    input_cn = 25L,
    crop_area_ha = 40L
  )
  orig_names <- names(joined)
  orig_lon <- joined$lon
  shares <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    year = 2000L,
    irrigated_share = 1L
  )
  out <- suppressMessages(whep:::.ci_regime_items(joined, shares))
  testthat::expect_identical(names(joined), orig_names)
  testthat::expect_identical(joined$lon, orig_lon)
  testthat::expect_equal(out$irrigated_share, 1)
  collapsed <- whep:::.ci_collapse_class_dt(
    dplyr::mutate(
      out,
      land_use = "cropland_irrigated_herbaceous",
      method_c_input = "m",
      method_unspatialized = "u",
      method_crop_weights = "w",
      method_regime = "r",
      method_residue_regime = "rr",
      method_regime_cn = "rc",
      method_manure_placement = "mp"
    ),
    "renormalised",
    "known_crops"
  )
  testthat::expect_equal(collapsed$c_input_mgc_ha_yr, 3)
  testthat::expect_equal(collapsed$input_cn, 25)
})

testthat::test_that("build_carbon_inputs yield_split runs natively on polity_code with parity", {
  d_area <- .rs_carbon_data()
  to_pol <- function(df) {
    whep::add_polity_code(
      df,
      code_column = "area_code",
      year_column = "year"
    ) |>
      dplyr::select(
        -dplyr::any_of(c(
          "area_code",
          "area_name",
          "area_iso3c",
          "polity_area_code",
          "polity_name",
          "polity_start_year",
          "polity_end_year",
          "mapping_status",
          "has_geometry"
        ))
      )
  }
  d_pol <- list(
    cropland = to_pol(d_area$cropland),
    crop_regime_share = to_pol(d_area$crop_regime_share),
    grass_natural = to_pol(d_area$grass_natural),
    regime_production = to_pol(d_area$regime_production),
    regime_ratio = to_pol(d_area$regime_ratio)
  )
  for (tbl in d_pol) {
    testthat::expect_false("area_code" %in% names(tbl))
    testthat::expect_true("polity_code" %in% names(tbl))
  }

  cfg <- list(method = "rotation_groups", regime = "yield_split")
  out_area <- suppressMessages(whep::build_carbon_inputs(
    resolution = "grid",
    crop_groups = cfg,
    data = d_area
  ))
  out_pol <- suppressMessages(whep::build_carbon_inputs(
    resolution = "grid",
    crop_groups = cfg,
    data = d_pol
  ))

  testthat::expect_true("polity_code" %in% names(out_pol))
  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_identical(nrow(out_pol), nrow(out_area))

  cmp_area <- dplyr::arrange(
    out_area,
    .data$lon,
    .data$lat,
    .data$year,
    .data$land_use
  )
  cmp_pol <- dplyr::arrange(
    out_pol,
    .data$lon,
    .data$lat,
    .data$year,
    .data$land_use
  )
  for (col in c(
    "c_input_mgc_ha_yr",
    "humified_fraction",
    "group_area_ha",
    "yield_split_c_share"
  )) {
    testthat::expect_equal(cmp_pol[[col]], cmp_area[[col]], tolerance = 1e-12)
  }
  testthat::expect_identical(
    cmp_pol$method_regime_split,
    cmp_area$method_regime_split
  )
  testthat::expect_identical(
    cmp_pol$method_residue_regime,
    cmp_area$method_residue_regime
  )

  # Mixed Boundary-1 inputs: pure polity_code cropland + legacy area_code
  # shares/grass/ratio normalize cleanly onto polity_code
  d_mixed <- d_area
  d_mixed$cropland <- d_pol$cropland
  out_mixed <- suppressMessages(whep::build_carbon_inputs(
    resolution = "grid",
    crop_groups = cfg,
    data = d_mixed
  ))
  testthat::expect_false("area_code" %in% names(out_mixed))
  testthat::expect_equal(
    dplyr::arrange(out_mixed, .data$lon, .data$lat, .data$year, .data$land_use)[
      c("c_input_mgc_ha_yr", "humified_fraction")
    ],
    cmp_pol[c("c_input_mgc_ha_yr", "humified_fraction")],
    tolerance = 1e-12
  )

  # Empty class tibble defaults to polity_code
  empty_cls <- whep:::.ci_empty_class_tibble()
  testthat::expect_true("polity_code" %in% names(empty_cls))
  testthat::expect_false("area_code" %in% names(empty_cls))
})

# -- Opt-in uncovered_ratio guard (#1537) ------------------------------------

testthat::test_that("crop_groups$uncovered_ratio defaults to area_split and aborts loudly when requested (#1537)", {
  testthat::expect_identical(
    whep:::.ci_group_config()$uncovered_ratio,
    "area_split"
  )
  testthat::expect_identical(
    whep:::.ci_group_config(list(uncovered_ratio = "abort"))$uncovered_ratio,
    "abort"
  )
  testthat::expect_error(
    whep:::.ci_group_config(list(uncovered_ratio = "guess")),
    "crop_groups"
  )

  # Drop wheat at 0.25 (dual-regime) from the supplied ratio table.
  data_gap <- .rs_carbon_data(.rs_ratio()[-1, ])

  # Default (omitted) and explicit uncovered_ratio = "area_split" are
  # bit-for-bit identical and stamp "no_ratio".
  out_default <- suppressMessages(whep::build_carbon_inputs(
    data = data_gap,
    crop_groups = list(method = "rotation_groups", regime = "yield_split")
  ))
  out_explicit <- suppressMessages(whep::build_carbon_inputs(
    data = data_gap,
    crop_groups = list(
      method = "rotation_groups",
      regime = "yield_split",
      uncovered_ratio = "area_split"
    )
  ))
  testthat::expect_identical(out_explicit, out_default)
  testthat::expect_true(any(grepl("no_ratio", out_default$method_regime_split)))

  # uncovered_ratio = "abort" fails loudly naming the uncovered key.
  err <- testthat::expect_error(
    suppressMessages(whep::build_carbon_inputs(
      data = data_gap,
      crop_groups = list(
        method = "rotation_groups",
        regime = "yield_split",
        uncovered_ratio = "abort"
      )
    )),
    class = "whep_regime_ratio_uncovered"
  )
  testthat::expect_match(conditionMessage(err), "ESP-1975-2025|ESP-1800-2025")
  testthat::expect_match(conditionMessage(err), "15")
  testthat::expect_match(conditionMessage(err), "2010")
  testthat::expect_match(conditionMessage(err), "0\\.25")

  # When all dual-regime cells are covered (olives at 0.25 is rainfed-only and
  # absent from .rs_ratio()), uncovered_ratio = "abort" succeeds identically to
  # default.
  data_full <- .rs_carbon_data(.rs_ratio())
  out_full_default <- suppressMessages(whep::build_carbon_inputs(
    data = data_full,
    crop_groups = list(method = "rotation_groups", regime = "yield_split")
  ))
  out_full_abort <- suppressMessages(whep::build_carbon_inputs(
    data = data_full,
    crop_groups = list(
      method = "rotation_groups",
      regime = "yield_split",
      uncovered_ratio = "abort"
    )
  ))
  testthat::expect_identical(out_full_abort, out_full_default)

  # Under regime = "area_split", ratios are unused so uncovered_ratio = "abort"
  # does not abort.
  out_area <- suppressMessages(whep::build_carbon_inputs(
    data = data_gap,
    crop_groups = list(
      method = "rotation_groups",
      regime = "area_split",
      uncovered_ratio = "abort"
    )
  ))
  testthat::expect_identical(
    out_area,
    suppressMessages(whep::build_carbon_inputs(
      data = data_gap,
      crop_groups = list(method = "rotation_groups", regime = "area_split")
    ))
  )
})

# -- Opt-in CBS residue anchor wiring (#1653) --------------------------------

.ci_anchor_fixture <- function() {
  prod <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~year, ~unit,    ~value,
    "BRA-1909-2025", 156L,            2536L,          NA_integer_,     2010L, "tonnes", 717462101,
    "BRA-1909-2025", 156L,            2536L,          NA_integer_,     2010L, "ha",     9076706,
    "MYS-1965-2025", 254L,            254L,           NA_integer_,     2010L, "tonnes", 83090935,
    "MYS-1965-2025", 254L,            254L,           NA_integer_,     2010L, "ha",     4850000,
    "ESP-1800-2025", 15L,             2511L,          NA_integer_,     2010L, "tonnes", 160,
    "ESP-1800-2025", 15L,             2511L,          NA_integer_,     2010L, "ha",     40
  )
  bound_prod <- tidyr::expand_grid(
    tibble::tribble(
      ~item_prod_code, ~yield_base,
      156L,            717462101 / 9076706,
      254L,            83090935 / 4850000,
      15L,             4.0
    ),
    tibble::tribble(
      ~polity_code,    ~factor,
      "ARG-1861-2025", 3.0,
      "CHL-1883-2025", 0.2
    ),
    year = 2001:2010
  ) |>
    dplyr::mutate(
      tonnes = 1000 * .data$yield_base * .data$factor,
      ha = 1000
    ) |>
    tidyr::pivot_longer(
      c("tonnes", "ha"),
      names_to = "unit",
      values_to = "value"
    ) |>
    dplyr::select("year", "polity_code", "item_prod_code", "unit", "value") |>
    dplyr::bind_rows(dplyr::select(
      prod,
      "year",
      "polity_code",
      "item_prod_code",
      "unit",
      "value"
    ))
  country_grid <- tibble::tribble(
    ~lon,   ~lat,   ~polity_code,    ~cell_area_frac,
    -47.25, -21.25, "BRA-1909-2025", 1,
    102.25,   3.25, "MYS-1965-2025", 1,
     -3.75,  40.25, "ESP-1800-2025", 1
  )
  crop_patterns <- tibble::tribble(
    ~lon,   ~lat,   ~item_prod_code, ~crop_area_ha,
    -47.25, -21.25, "156",           9076706,
    102.25,   3.25, "254",           4850000,
     -3.75,  40.25, "15",            40
  )
  shares <- tibble::tribble(
    ~lon,   ~lat,   ~polity_code,    ~item_prod_code, ~year, ~irrigated_share,
    -47.25, -21.25, "BRA-1909-2025", 156L,            2010L, 0.4,
    102.25,   3.25, "MYS-1965-2025", 254L,            2010L, 0.3,
     -3.75,  40.25, "ESP-1800-2025", 15L,             2010L, 0.25
  )
  ratio <- tibble::tribble(
    ~lon,   ~lat,   ~polity_code,    ~item_prod_code, ~year, ~ratio_unbounded,
    -47.25, -21.25, "BRA-1909-2025", 156L,            2010L, 1.5,
    102.25,   3.25, "MYS-1965-2025", 254L,            2010L, 1.4,
     -3.75,  40.25, "ESP-1800-2025", 15L,             2010L, 1.8
  )
  grass <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,   ~c_input_mgc_ha_yr,
    ~humified_fraction, ~method_c_input,
    -3.75, 40.25, "ESP-1800-2025", 2010L, "grassland", 1.0,
    0.12,               "g"
  )
  manure <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~land_use,  ~crop, ~applied_c, ~applied_n,
    2010L, "ESP-1800-2025", NA_character_,  "Cropland", "15",  0,          0
  )
  fodder_patterns <- tibble::tribble(
    ~lon,  ~lat,  ~item_prod_code, ~crop_area_ha,
    -3.75, 40.25, "641",           1
  )
  list(
    prod = prod,
    data = list(
      country_grid = country_grid,
      crop_patterns = crop_patterns,
      manure = manure,
      fodder_patterns = fodder_patterns,
      grass_natural = grass,
      crop_regime_share = shares,
      regime_ratio = ratio,
      regime_production = bound_prod,
      residue_humification = whep::residue_humification
    )
  )
}

testthat::test_that("build_carbon_inputs threads crop_groups$residue_anchor end-to-end (#1653)", {
  testthat::expect_identical(
    whep:::.ci_group_config()$residue_anchor,
    "ensemble"
  )
  testthat::expect_identical(
    whep:::.ci_group_config(list(
      residue_anchor = "cbs_anchored"
    ))$residue_anchor,
    "cbs_anchored"
  )
  testthat::expect_error(
    whep:::.ci_group_config(list(residue_anchor = "guess")),
    "crop_groups"
  )
  testthat::expect_error(
    whep:::.ci_part_factors(
      tibble::tibble(),
      residue_anchor = "guess"
    ),
    class = "rlang_error"
  )

  fx <- .ci_anchor_fixture()
  testthat::local_mocked_bindings(
    get_primary_production = function(years = NULL, example = FALSE) fx$prod,
    .package = "whep"
  )

  run_ci <- function(cg, res = "grid", data = fx$data) {
    suppressWarnings(suppressMessages(whep::build_carbon_inputs(
      resolution = res,
      data = data,
      crop_groups = cg,
      method_crop_weights = "static",
      method_manure_placement = "crop_area"
    )))
  }

  # Default (omitted) and explicit residue_anchor = "ensemble" are bit-for-bit
  # identical and stamp "ensemble" on cropland rows, NA on grassland.
  out_def <- run_ci(list(method = "rotation_groups", regime = "yield_split"))
  out_ens <- run_ci(list(
    method = "rotation_groups",
    regime = "yield_split",
    residue_anchor = "ensemble"
  ))
  out_anc <- run_ci(list(
    method = "rotation_groups",
    regime = "yield_split",
    residue_anchor = "cbs_anchored"
  ))
  testthat::expect_identical(out_def, out_ens)
  is_crop <- whep:::.soc_is_cropland(out_ens$land_use)
  testthat::expect_true(all(
    out_ens$method_residue_anchor[is_crop] == "ensemble"
  ))
  testthat::expect_true(all(is.na(out_ens$method_residue_anchor[!is_crop])))
  testthat::expect_true(all(
    out_anc$method_residue_anchor[whep:::.soc_is_cropland(out_anc$land_use)] ==
      "cbs_anchored"
  ))
  testthat::expect_true(all(is.na(
    out_anc$method_residue_anchor[!whep:::.soc_is_cropland(out_anc$land_use)]
  )))

  # Polity resolution carries method_residue_anchor through as well.
  pol_anc <- run_ci(
    list(
      method = "rotation_groups",
      regime = "yield_split",
      residue_anchor = "cbs_anchored"
    ),
    res = "polity"
  )
  pol_crop <- whep:::.soc_is_cropland(pol_anc$land_use)
  testthat::expect_true(all(
    pol_anc$method_residue_anchor[pol_crop] == "cbs_anchored"
  ))
  testthat::expect_true(all(is.na(pol_anc$method_residue_anchor[!pol_crop])))

  # Sugar cane (BRA) and oil palm (MYS) carbon inputs drop strictly in both
  # rainfed and irrigated groups; wheat (ESP) is bit-for-bit unchanged.
  by_pol <- function(df, pol) {
    sub <- df[df$polity_code == pol & whep:::.soc_is_cropland(df$land_use), ]
    sub[order(sub$land_use), ]
  }
  for (pol in c("BRA-1909-2025", "MYS-1965-2025")) {
    e_sub <- by_pol(out_ens, pol)
    a_sub <- by_pol(out_anc, pol)
    testthat::expect_identical(nrow(a_sub), 2L)
    testthat::expect_true(all(
      a_sub$c_input_mgc_ha_yr < e_sub$c_input_mgc_ha_yr
    ))
  }
  esp_ens <- by_pol(out_ens, "ESP-1800-2025")
  esp_anc <- by_pol(out_anc, "ESP-1800-2025")
  testthat::expect_identical(
    dplyr::select(esp_anc, -"method_residue_anchor"),
    dplyr::select(esp_ens, -"method_residue_anchor")
  )

  # Exact CBS Hassuani (0.14) and Malaysia NBS (60/83.09) residue conservation
  # across the two regimes under cbs_anchored (< 1e-9 relative error).
  sci_anc <- suppressWarnings(suppressMessages(whep::build_soil_carbon_inputs(
    resolution = "grid",
    data = fx$data,
    method_crop_weights = "static",
    method_manure_placement = "crop_area",
    residue_anchor = "cbs_anchored"
  )))
  sci_ens <- suppressWarnings(suppressMessages(whep::build_soil_carbon_inputs(
    resolution = "grid",
    data = fx$data,
    method_crop_weights = "static",
    method_manure_placement = "crop_area",
    residue_anchor = "ensemble"
  )))
  ctx_anc <- whep:::.ci_regime_context(
    fx$data,
    2010L,
    whep:::.ci_group_config(list(residue_anchor = "cbs_anchored"))
  )
  items_anc <- whep:::.ci_regime_items(
    sci_anc,
    fx$data$crop_regime_share,
    ctx_anc
  )
  parts_anc <- dplyr::bind_rows(
    whep:::.ci_regime_part(items_anc, FALSE, ctx_anc$humification),
    whep:::.ci_regime_part(items_anc, TRUE, ctx_anc$humification)
  )
  sums_anc <- parts_anc |>
    dplyr::summarise(
      res_c = sum(.data$residue_c_mgc_ha_yr * .data$crop_area_ha),
      res_n = sum(.data$residue_n_mgn_ha_yr * .data$crop_area_ha),
      .by = c("polity_code", "item_prod_code")
    ) |>
    dplyr::inner_join(
      sci_anc |>
        dplyr::transmute(
          polity_code = .data$polity_code,
          item_prod_code = .data$item_prod_code,
          ref_c = .data$residue_c_mgc_ha_yr * .data$crop_area_ha,
          ref_n = .data$residue_n_mgn_ha_yr * .data$crop_area_ha
        ),
      by = c("polity_code", "item_prod_code")
    )
  testthat::expect_equal(sums_anc$res_c, sums_anc$ref_c, tolerance = 1e-9)
  testthat::expect_equal(sums_anc$res_n, sums_anc$ref_n, tolerance = 1e-9)

  # Pre-built CBS-anchored cropland matches turnkey build_carbon_inputs().
  d_pre <- fx$data
  d_pre$cropland <- sci_anc
  out_pre <- run_ci(
    list(
      method = "rotation_groups",
      regime = "yield_split",
      residue_anchor = "cbs_anchored"
    ),
    data = d_pre
  )
  testthat::expect_equal(out_pre, out_anc, tolerance = 1e-12)

  # Single cropland class (method = "none") also threads residue_anchor into
  # .sci_build() and stamps method_residue_anchor.
  single_ens <- run_ci(list(method = "none", residue_anchor = "ensemble"))
  single_anc <- run_ci(list(method = "none", residue_anchor = "cbs_anchored"))
  testthat::expect_lt(
    single_anc$c_input_mgc_ha_yr[single_anc$polity_code == "BRA-1909-2025"],
    single_ens$c_input_mgc_ha_yr[single_ens$polity_code == "BRA-1909-2025"]
  )
  testthat::expect_lt(
    single_anc$c_input_mgc_ha_yr[single_anc$polity_code == "MYS-1965-2025"],
    single_ens$c_input_mgc_ha_yr[single_ens$polity_code == "MYS-1965-2025"]
  )
  testthat::expect_identical(
    unique(single_anc$method_residue_anchor[
      single_anc$land_use == "cropland"
    ]),
    "cbs_anchored"
  )

  # Conflict guards abort cleanly on mismatched pre-built cropland or data$npp.
  d_ens <- fx$data
  d_ens$cropland <- sci_ens
  testthat::expect_error(
    run_ci(
      list(
        method = "rotation_groups",
        regime = "yield_split",
        residue_anchor = "cbs_anchored"
      ),
      data = d_ens
    ),
    class = "whep_ci_residue_anchor_conflict"
  )
  testthat::expect_error(
    run_ci(
      list(
        method = "rotation_groups",
        regime = "yield_split",
        residue_anchor = "ensemble"
      ),
      data = d_pre
    ),
    class = "whep_ci_residue_anchor_conflict"
  )
  d_npp <- fx$data
  d_npp$npp <- suppressWarnings(whep:::.sci_npp_from_primary_prod(fx$prod))
  testthat::expect_error(
    run_ci(
      list(
        method = "rotation_groups",
        regime = "yield_split",
        residue_anchor = "cbs_anchored"
      ),
      data = d_npp
    ),
    class = "whep_sci_residue_anchor_conflict"
  )
})

testthat::test_that(".ci_collapse_class_dt handles multi-stamp bitmasks, fallback, and zero-weight groups", {
  # Cover 3-8 stamps (bitmask fast path), >8 stamps (fallback path), varying
  # method columns, and a zero-area/zero-carbon-mass group (mean fallback).
  many_stamps <- paste0("rule_", sprintf("%02d", seq_len(10L)))
  joined <- tibble::tibble(
    lon = c(rep(0.25, 10L), 0.75, 0.75),
    lat = rep(40.25, 12L),
    polity_code = rep("ESP-1978-2025", 12L),
    year = rep(2015L, 12L),
    land_use = c(
      rep("cropland_rainfed_herbaceous", 10L),
      rep("cropland_rainfed_olive", 2L)
    ),
    total_c_input_mgc_ha_yr = c(rep(2.0, 10L), 4.0, 6.0),
    humified_fraction = c(rep(0.2, 10L), 0.1, 0.3),
    input_cn = c(rep(25, 10L), 20, 40),
    crop_area_ha = c(rep(10, 10L), 0, 0),
    method_c_input = c("m1", rep("m2", 11L)),
    method_unspatialized = rep("fodder_pattern", 12L),
    method_crop_weights = rep("spatialized", 12L),
    method_regime = rep("yield_split", 12L),
    method_regime_split = c(
      "yield_ratio",
      "no_ratio",
      "trivial_rainfed_only",
      "area_split",
      rep("yield_ratio", 6L),
      NA_character_,
      NA_character_
    ),
    method_residue_regime = c(many_stamps, NA_character_, NA_character_),
    method_regime_cn = c(
      rep("part_input_cn", 10L),
      "crop_input_cn",
      "crop_input_cn"
    ),
    method_manure_placement = rep("livestock", 12L),
    method_residue_anchor = c("ensemble", rep("cbs_anchored", 11L))
  )
  out <- whep:::.ci_collapse_class_dt(joined, "renormalised", "known_crops")
  testthat::expect_identical(nrow(out), 2L)
  herb <- out[out$land_use == "cropland_rainfed_herbaceous", , drop = FALSE]
  olive <- out[out$land_use == "cropland_rainfed_olive", , drop = FALSE]
  testthat::expect_identical(
    herb$method_regime_split,
    "area_split|no_ratio|trivial_rainfed_only|yield_ratio"
  )
  testthat::expect_identical(
    herb$method_residue_regime,
    paste(many_stamps, collapse = "|")
  )
  testthat::expect_identical(herb$method_c_input, "m1")
  testthat::expect_identical(herb$method_residue_anchor, "ensemble")
  testthat::expect_equal(olive$c_input_mgc_ha_yr, 5.0)
  testthat::expect_equal(olive$humified_fraction, 0.2)
  testthat::expect_equal(olive$input_cn, 30.0)
  testthat::expect_true(is.na(olive$method_regime_split))
})

testthat::test_that(".ci_finalise polity rule union and build_carbon_inputs restricted provenance match contract", {
  toks <- paste0("tok_", sprintf("%02d", seq_len(14L)))
  df <- tibble::tibble(
    lon = c(0.25, 0.75, 1.25),
    lat = rep(40.25, 3L),
    polity_code = rep("ESP-1978-2025", 3L),
    year = rep(2015L, 3L),
    land_use = rep("cropland_rainfed_herbaceous", 3L),
    c_input_mgc_ha_yr = c(2.0, 4.0, 6.0),
    humified_fraction = c(0.1, 0.2, 0.3),
    class_area_ha = c(10, 30, 10),
    yield_split_c_share = c(0.5, 1.0, 0.0),
    method_c_input = rep("humified_weighted_rotation_groups", 3L),
    method_regime_split = c(
      "yield_ratio|no_ratio",
      "area_split",
      "yield_ratio"
    ),
    method_residue_regime = c(
      paste(toks[1:7], collapse = "|"),
      paste(toks[8:14], collapse = "|"),
      toks[1]
    ),
    method_regime_cn = c(NA_character_, NA_character_, NA_character_)
  )
  pol <- whep:::.ci_finalise(df, resolution = "polity", land_use = NULL)
  testthat::expect_identical(nrow(pol), 1L)
  testthat::expect_equal(pol$c_input_mgc_ha_yr, (20 + 120 + 60) / 50)
  testthat::expect_identical(
    pol$method_regime_split,
    "area_split|no_ratio|yield_ratio"
  )
  testthat::expect_identical(
    pol$method_residue_regime,
    paste(toks, collapse = "|")
  )
  testthat::expect_true(is.na(pol$method_regime_cn))

  # Restricted provenance propagates through build_carbon_inputs().
  d <- .ci_test_data()
  d$cropland <- whep::whep_carry_access(
    d$cropland,
    whep:::.mark_access(tibble::tibble(x = 1), "restricted")
  )
  res <- whep::build_carbon_inputs(
    resolution = "grid",
    data = d,
    crop_groups = list(method = "none")
  )
  testthat::expect_identical(whep::whep_data_access(res), "restricted")
})

# -- Invariants: conservation, linearity, permutation, zero-input -------------

.ci_inv_data <- function() {
  h <- whep:::.sci_humification_lookup(whep::residue_humification)
  cropland <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_prod_code, ~year, ~crop_area_ha,
    ~residue_c_mgc_ha_yr, ~root_c_mgc_ha_yr, ~weed_c_mgc_ha_yr,
    ~manure_c_mgc_ha_yr, ~input_cn,
    0.25, 40.25, "ESP-1800-2025", "15",  2010L, 40, 1.20, 0.80, 0.10, 0.50, 25,
    0.25, 40.25, "ESP-1800-2025", "56",  2010L, 30, 1.60, 0.90, 0.00, 0.30, 30,
    0.25, 40.25, "ESP-1800-2025", "260", 2010L, 20, 0.70, 0.50, 0.20, 0.00, 40,
    0.75, 40.25, "ESP-1800-2025", "15",  2010L, 50, 1.10, 0.70, 0.05, 0.40, 26,
    0.75, 40.25, "ESP-1800-2025", "27",  2010L, 25, 1.30, 0.90, 0.00, 0.60, 22,
    2.25, 46.25, "FRA-1945-2025", "15",  2010L, 60, 1.40, 0.85, 0.15, 0.45, 24,
    2.25, 46.25, "FRA-1945-2025", "15",  2011L, 80, 1.50, 0.90, 0.10, 0.50, 23
  ) |>
    dplyr::mutate(
      total_c_input_mgc_ha_yr = .data$residue_c_mgc_ha_yr +
        .data$root_c_mgc_ha_yr +
        .data$weed_c_mgc_ha_yr +
        .data$manure_c_mgc_ha_yr,
      humified_fraction = (.data$residue_c_mgc_ha_yr *
        h$crop_residue +
        .data$root_c_mgc_ha_yr * h$root +
        .data$weed_c_mgc_ha_yr * h$weed +
        .data$manure_c_mgc_ha_yr * h$manure) /
        .data$total_c_input_mgc_ha_yr,
      method_c_input = "humified_weighted",
      method_unspatialized = "fodder_pattern",
      method_crop_weights = "spatialized",
      method_manure_placement = "livestock"
    )
  crop_area <- dplyr::select(
    cropland,
    "lon",
    "lat",
    "polity_code",
    "item_prod_code",
    "year",
    "crop_area_ha"
  )
  shares <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_prod_code, ~year, ~irrigated_share,
    0.25, 40.25, "ESP-1800-2025", "15",  2010L, 0.25,
    0.25, 40.25, "ESP-1800-2025", "56",  2010L, 0.00,
    0.25, 40.25, "ESP-1800-2025", "260", 2010L, 1.00,
    0.75, 40.25, "ESP-1800-2025", "15",  2010L, 0.60,
    0.75, 40.25, "ESP-1800-2025", "27",  2010L, 0.90,
    2.25, 46.25, "FRA-1945-2025", "15",  2010L, 0.40,
    2.25, 46.25, "FRA-1945-2025", "15",  2011L, 0.50
  )
  ratio <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_prod_code, ~year, ~ratio_unbounded,
    0.25, 40.25, "ESP-1800-2025", 15L,  2010L, 1.8,
    0.25, 40.25, "ESP-1800-2025", 56L,  2010L, 2.0,
    0.25, 40.25, "ESP-1800-2025", 260L, 2010L, 1.5,
    0.75, 40.25, "ESP-1800-2025", 15L,  2010L, 1.6,
    0.75, 40.25, "ESP-1800-2025", 27L,  2010L, 1.3,
    2.25, 46.25, "FRA-1945-2025", 15L,  2010L, 1.4,
    2.25, 46.25, "FRA-1945-2025", 15L,  2011L, 1.5
  )
  prod <- tidyr::expand_grid(
    tibble::tribble(
      ~item_prod_code, ~yield_base,
      15L,  4.0,
      56L,  6.0,
      260L, 2.0,
      27L,  5.0
    ),
    tibble::tribble(
      ~polity_code,    ~factor,
      "ESP-1800-2025", 1.0,
      "FRA-1945-2025", 1.2,
      "ARG-1861-2025", 3.0,
      "CHL-1883-2025", 0.2
    ),
    year = c(2010L, 2011L)
  ) |>
    dplyr::mutate(
      tonnes = 1000 * .data$yield_base * .data$factor,
      ha = 1000
    ) |>
    tidyr::pivot_longer(
      c("tonnes", "ha"),
      names_to = "unit",
      values_to = "value"
    ) |>
    dplyr::select("year", "polity_code", "item_prod_code", "unit", "value")
  grass_natural <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~year, ~land_use,
    ~c_input_mgc_ha_yr, ~humified_fraction, ~method_c_input,
    0.25, 40.25, "ESP-1800-2025", 2010L, "grassland", 4.0, 0.12, "lpjml",
    0.75, 40.25, "ESP-1800-2025", 2010L, "grassland", 2.0, 0.18, "lpjml",
    0.75, 40.25, "ESP-1800-2025", 2010L, "natural",   6.0, 0.30, "lpjml",
    2.25, 46.25, "FRA-1945-2025", 2010L, "grassland", 3.5, 0.15, "lpjml",
    2.25, 46.25, "FRA-1945-2025", 2011L, "natural",   5.5, 0.32, "lpjml"
  )
  land_use <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~year, ~land_use, ~area_ha,
    0.25, 40.25, "ESP-1800-2025", 2010L, "grassland", 90,
    0.75, 40.25, "ESP-1800-2025", 2010L, "grassland", 10,
    0.75, 40.25, "ESP-1800-2025", 2010L, "natural",   40,
    2.25, 46.25, "FRA-1945-2025", 2010L, "grassland", 70,
    2.25, 46.25, "FRA-1945-2025", 2011L, "natural",   50
  )
  list(
    cropland = cropland,
    crop_area = crop_area,
    grass_natural = grass_natural,
    land_use = land_use,
    crop_regime_share = shares,
    regime_ratio = ratio,
    regime_production = prod
  )
}

testthat::test_that("carbon and humified mass are conserved across grid and polity rollups", {
  testthat::skip_if_not_installed("pointblank")
  d <- .ci_inv_data()

  # Single-class cropland: raw crop mass == grid mass == polity mass.
  g_none <- whep::build_carbon_inputs(
    resolution = "grid",
    data = d,
    crop_groups = list(method = "none")
  )
  p_none <- whep::build_carbon_inputs(
    resolution = "polity",
    data = d,
    crop_groups = list(method = "none")
  )
  raw_mass <- d$cropland |>
    dplyr::summarise(
      area = sum(.data$crop_area_ha),
      c_mass = sum(.data$total_c_input_mgc_ha_yr * .data$crop_area_ha),
      hf_mass = sum(
        .data$humified_fraction *
          .data$total_c_input_mgc_ha_yr *
          .data$crop_area_ha
      ),
      .by = c("polity_code", "year")
    )
  p_crop <- p_none[p_none$land_use == "cropland", ] |>
    dplyr::inner_join(raw_mass, by = c("polity_code", "year"))
  testthat::expect_equal(
    p_crop$c_input_mgc_ha_yr * p_crop$area,
    p_crop$c_mass,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    p_crop$humified_fraction * p_crop$c_input_mgc_ha_yr * p_crop$area,
    p_crop$hf_mass,
    tolerance = 1e-12
  )

  # Grouped cropland (area_split and yield_split): grid -> polity conserves
  # total C mass, humified C mass, and yield-split C mass per polity-year-lu.
  for (reg in c("area_split", "yield_split")) {
    cfg <- list(method = "rotation_groups", regime = reg)
    g <- suppressMessages(whep::build_carbon_inputs(
      resolution = "grid",
      data = d,
      crop_groups = cfg
    ))
    p <- suppressMessages(whep::build_carbon_inputs(
      resolution = "polity",
      data = d,
      crop_groups = cfg
    ))

    # Non-negativity and bounded-fraction invariants via pointblank.
    pointblank::expect_col_vals_gte(g, "c_input_mgc_ha_yr", 0)
    pointblank::expect_col_vals_between(g, "humified_fraction", 0, 1)
    pointblank::expect_col_vals_gte(p, "c_input_mgc_ha_yr", 0)
    pointblank::expect_col_vals_between(p, "humified_fraction", 0, 1)
    g_crops <- g[whep:::.soc_is_cropland(g$land_use), ]
    pointblank::expect_col_vals_gt(g_crops, "group_area_ha", 0)
    pointblank::expect_col_vals_between(g_crops, "yield_split_c_share", 0, 1)
    pointblank::expect_col_vals_gt(g_crops, "input_cn", 0)

    # Grid-to-polity mass conservation for every cropland group.
    g_sum <- g_crops |>
      dplyr::summarise(
        area = sum(.data$group_area_ha),
        c_mass = sum(.data$c_input_mgc_ha_yr * .data$group_area_ha),
        hf_mass = sum(
          .data$humified_fraction *
            .data$c_input_mgc_ha_yr *
            .data$group_area_ha
        ),
        ys_mass = sum(
          .data$yield_split_c_share *
            .data$c_input_mgc_ha_yr *
            .data$group_area_ha
        ),
        .by = c("polity_code", "year", "land_use")
      )
    p_chk <- p[whep:::.soc_is_cropland(p$land_use), ] |>
      dplyr::inner_join(g_sum, by = c("polity_code", "year", "land_use"))
    testthat::expect_identical(nrow(p_chk), nrow(g_sum))
    testthat::expect_equal(
      p_chk$c_input_mgc_ha_yr * p_chk$area,
      p_chk$c_mass,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      p_chk$humified_fraction * p_chk$c_input_mgc_ha_yr * p_chk$area,
      p_chk$hf_mass,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      p_chk$yield_split_c_share * p_chk$c_input_mgc_ha_yr * p_chk$area,
      p_chk$ys_mass,
      tolerance = 1e-12
    )

    # Under area_split, total cropland area and C mass equal raw crops.
    if (identical(reg, "area_split")) {
      tot_area <- g_crops |>
        dplyr::summarise(
          area = sum(.data$group_area_ha),
          c_mass = sum(.data$c_input_mgc_ha_yr * .data$group_area_ha),
          .by = c("polity_code", "year")
        ) |>
        dplyr::inner_join(raw_mass, by = c("polity_code", "year"))
      testthat::expect_equal(
        tot_area$area.x,
        tot_area$area.y,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        tot_area$c_mass.x,
        tot_area$c_mass.y,
        tolerance = 1e-12
      )
    }

    # Grassland and natural grid -> polity conservation using land_use areas.
    gn_g <- g[!whep:::.soc_is_cropland(g$land_use), ] |>
      dplyr::inner_join(
        d$land_use,
        by = c("lon", "lat", "polity_code", "year", "land_use")
      ) |>
      dplyr::summarise(
        area = sum(.data$area_ha),
        c_mass = sum(.data$c_input_mgc_ha_yr * .data$area_ha),
        hf_mass = sum(
          .data$humified_fraction * .data$c_input_mgc_ha_yr * .data$area_ha
        ),
        .by = c("polity_code", "year", "land_use")
      )
    gn_p <- p[!whep:::.soc_is_cropland(p$land_use), ] |>
      dplyr::inner_join(gn_g, by = c("polity_code", "year", "land_use"))
    testthat::expect_equal(
      gn_p$c_input_mgc_ha_yr * gn_p$area,
      gn_p$c_mass,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      gn_p$humified_fraction * gn_p$c_input_mgc_ha_yr * gn_p$area,
      gn_p$hf_mass,
      tolerance = 1e-12
    )
  }
})

testthat::test_that("carbon densities scale linearly and areas scale invariantly", {
  d <- .ci_inv_data()
  k_c <- 3.7
  k_a <- 2.5

  d_c <- d
  c_cols <- c(
    "residue_c_mgc_ha_yr",
    "root_c_mgc_ha_yr",
    "weed_c_mgc_ha_yr",
    "manure_c_mgc_ha_yr",
    "total_c_input_mgc_ha_yr"
  )
  for (col in c_cols) {
    d_c$cropland[[col]] <- d_c$cropland[[col]] * k_c
  }
  d_c$grass_natural$c_input_mgc_ha_yr <- d_c$grass_natural$c_input_mgc_ha_yr *
    k_c

  d_a <- d
  d_a$cropland$crop_area_ha <- d_a$cropland$crop_area_ha * k_a
  d_a$crop_area$crop_area_ha <- d_a$crop_area$crop_area_ha * k_a
  d_a$land_use$area_ha <- d_a$land_use$area_ha * k_a

  configs <- list(
    list(method = "none"),
    list(method = "rotation_groups", regime = "area_split"),
    list(method = "rotation_groups", regime = "yield_split")
  )
  for (cfg in configs) {
    for (res in c("grid", "polity")) {
      sort_keys <- if (identical(res, "grid")) {
        c("lon", "lat", "polity_code", "year", "land_use")
      } else {
        c("polity_code", "year", "land_use")
      }
      sort_tbl <- function(x) {
        dplyr::arrange(x, dplyr::across(dplyr::all_of(sort_keys)))
      }
      base <- suppressMessages(whep::build_carbon_inputs(
        resolution = res,
        data = d,
        crop_groups = cfg
      )) |>
        sort_tbl()
      sc_c <- suppressMessages(whep::build_carbon_inputs(
        resolution = res,
        data = d_c,
        crop_groups = cfg
      )) |>
        sort_tbl()
      sc_a <- suppressMessages(whep::build_carbon_inputs(
        resolution = res,
        data = d_a,
        crop_groups = cfg
      )) |>
        sort_tbl()

      # Scaling all carbon densities by k_c scales c_input_mgc_ha_yr by k_c
      # and leaves humified_fraction, input_cn, area, and shares unchanged.
      testthat::expect_equal(
        sc_c$c_input_mgc_ha_yr,
        base$c_input_mgc_ha_yr * k_c,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        sc_c$humified_fraction,
        base$humified_fraction,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        sc_c$yield_split_c_share,
        base$yield_split_c_share,
        tolerance = 1e-12
      )
      if (rlang::has_name(base, "input_cn")) {
        testthat::expect_equal(sc_c$input_cn, base$input_cn, tolerance = 1e-12)
      }
      if (rlang::has_name(base, "group_area_ha")) {
        testthat::expect_equal(
          sc_c$group_area_ha,
          base$group_area_ha,
          tolerance = 1e-12
        )
      }

      # Scaling all areas by k_a leaves densities and fractions invariant and
      # scales group_area_ha by k_a.
      testthat::expect_equal(
        sc_a$c_input_mgc_ha_yr,
        base$c_input_mgc_ha_yr,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        sc_a$humified_fraction,
        base$humified_fraction,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        sc_a$yield_split_c_share,
        base$yield_split_c_share,
        tolerance = 1e-12
      )
      if (rlang::has_name(base, "group_area_ha")) {
        testthat::expect_equal(
          sc_a$group_area_ha,
          base$group_area_ha * k_a,
          tolerance = 1e-12
        )
      }
    }
  }
})

testthat::test_that("build_carbon_inputs is permutation-invariant across input row orderings", {
  d <- .ci_inv_data()
  rev_df <- function(x) x[rev(seq_len(nrow(x))), , drop = FALSE]
  d_perm <- list(
    cropland = rev_df(d$cropland),
    crop_area = rev_df(d$crop_area),
    grass_natural = rev_df(d$grass_natural),
    land_use = rev_df(d$land_use),
    crop_regime_share = rev_df(d$crop_regime_share),
    regime_ratio = rev_df(d$regime_ratio),
    regime_production = rev_df(d$regime_production)
  )

  configs <- list(
    list(method = "none"),
    list(method = "rotation_groups", regime = "area_split"),
    list(method = "rotation_groups", regime = "yield_split")
  )
  for (cfg in configs) {
    for (res in c("grid", "polity")) {
      sort_keys <- if (identical(res, "grid")) {
        c("lon", "lat", "polity_code", "year", "land_use")
      } else {
        c("polity_code", "year", "land_use")
      }
      sort_tbl <- function(x) {
        dplyr::arrange(x, dplyr::across(dplyr::all_of(sort_keys)))
      }
      a <- suppressMessages(whep::build_carbon_inputs(
        resolution = res,
        data = d,
        crop_groups = cfg
      )) |>
        sort_tbl()
      b <- suppressMessages(whep::build_carbon_inputs(
        resolution = res,
        data = d_perm,
        crop_groups = cfg
      )) |>
        sort_tbl()
      testthat::expect_identical(names(a), names(b))
      testthat::expect_identical(nrow(a), nrow(b))
      for (col in names(a)) {
        if (is.numeric(a[[col]])) {
          testthat::expect_equal(a[[col]], b[[col]], tolerance = 1e-12)
        } else {
          testthat::expect_identical(a[[col]], b[[col]])
        }
      }
    }
  }
})

testthat::test_that("zero carbon density and zero weights satisfy zero-input identity without NaN", {
  cropland_zero <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_prod_code, ~year,
    ~total_c_input_mgc_ha_yr, ~humified_fraction, ~input_cn,
    ~method_c_input, ~crop_area_ha,
    0.25, 40.25, "ESP-1800-2025", "15", 2010L, 0.0, 0.15, 20, "m", 40,
    0.25, 40.25, "ESP-1800-2025", "27", 2010L, 0.0, 0.25, 40, "m", 60,
    0.75, 40.25, "ESP-1800-2025", "15", 2010L, 0.0, 0.30, 30, "m", 20
  )
  gn_zero <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~year, ~land_use,
    ~c_input_mgc_ha_yr, ~humified_fraction, ~method_c_input,
    0.25, 40.25, "ESP-1800-2025", 2010L, "grassland", 0.0, 0.10, "g",
    0.75, 40.25, "ESP-1800-2025", 2010L, "grassland", 0.0, 0.30, "g"
  )
  g <- whep::build_carbon_inputs(
    resolution = "grid",
    crop_groups = list(method = "none"),
    data = list(cropland = cropland_zero, grass_natural = gn_zero)
  )
  p <- whep::build_carbon_inputs(
    resolution = "polity",
    crop_groups = list(method = "none"),
    data = list(cropland = cropland_zero, grass_natural = gn_zero)
  )

  testthat::expect_true(all(g$c_input_mgc_ha_yr == 0))
  testthat::expect_false(any(is.nan(g$c_input_mgc_ha_yr)))
  testthat::expect_false(any(is.nan(g$humified_fraction)))
  testthat::expect_equal(
    g$humified_fraction[g$lon == 0.25 & g$land_use == "cropland"],
    0.20
  )
  testthat::expect_equal(
    g$input_cn[g$lon == 0.25 & g$land_use == "cropland"],
    30
  )

  testthat::expect_true(all(p$c_input_mgc_ha_yr == 0))
  testthat::expect_false(any(is.nan(p$c_input_mgc_ha_yr)))
  testthat::expect_false(any(is.nan(p$humified_fraction)))
  testthat::expect_equal(
    p$humified_fraction[p$land_use == "grassland"],
    0.20
  )

  # Unweighted fallback when grassland has no land_use area at polity grain.
  gn_pos <- dplyr::mutate(gn_zero, c_input_mgc_ha_yr = c(2.0, 6.0))
  p_unw <- whep::build_carbon_inputs(
    resolution = "polity",
    crop_groups = list(method = "none"),
    data = list(cropland = cropland_zero, grass_natural = gn_pos)
  )
  testthat::expect_equal(
    p_unw$c_input_mgc_ha_yr[p_unw$land_use == "grassland"],
    4.0
  )
})

# -- Private helper unit & algebraic identities -------------------------------

testthat::test_that(".ci_national_yield computes tonnes/ha, sums duplicates, and filters units", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,       ~value,
    2010L, "ESP-1800-2025", 15L,             "tonnes",    100,
    2010L, "ESP-1800-2025", 15L,             "tonnes",    60,
    2010L, "ESP-1800-2025", 15L,             "ha",        40,
    2010L, "ESP-1800-2025", 15L,             "1000 head", 999,
    2010L, "ESP-1800-2025", 27L,             "tonnes",    0,
    2010L, "ESP-1800-2025", 27L,             "ha",        25,
    2010L, "ESP-1800-2025", 44L,             "tonnes",    NA_real_,
    2010L, "ESP-1800-2025", 44L,             "ha",        10,
    2011L, "ESP-1800-2025", 15L,             "tonnes",    250,
    2011L, "ESP-1800-2025", 15L,             "ha",        50
  )
  all_y <- whep:::.ci_national_yield(prod, years = NULL) |>
    dplyr::arrange(.data$year)
  testthat::expect_identical(nrow(all_y), 2L)
  testthat::expect_equal(all_y$yield_t_ha, c(4.0, 5.0))
  testthat::expect_identical(all_y$item_prod_code, c(15L, 15L))

  y2011 <- whep:::.ci_national_yield(prod, years = 2011L)
  testthat::expect_identical(nrow(y2011), 1L)
  testthat::expect_equal(y2011$yield_t_ha, 5.0)

  # Empty slice preserves exact schema and types.
  empty_y <- whep:::.ci_national_yield(prod, years = 1999L)
  testthat::expect_identical(nrow(empty_y), 0L)
  testthat::expect_identical(
    names(empty_y),
    c("polity_code", "item_prod_code", "year", "yield_t_ha")
  )

  # Missing required column aborts loudly.
  testthat::expect_error(
    whep:::.ci_national_yield(dplyr::select(prod, -"value")),
    "regime_production"
  )
})

testthat::test_that(".ci_layer_regime_share and .ci_crop_area satisfy share and area conservation", {
  layer <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    0.25, 5.25, "ARM-1991-2025", "15",            2010L, 60,          40,
    0.75, 5.25, "ARM-1991-2025", "27",            2010L, 0,           0,
    1.25, 5.25, "ARM-1991-2025", "56",            2010L, 0,           25
  )
  sh <- whep:::.ci_layer_regime_share(layer)
  testthat::expect_equal(sh$irrigated_share, c(0.4, 0.0, 1.0))

  empty_sh <- whep:::.ci_layer_regime_share(layer[0L, ])
  testthat::expect_identical(nrow(empty_sh), 0L)
  testthat::expect_true("irrigated_share" %in% names(empty_sh))

  # Border cell split between two polities conserves pattern crop area.
  cg <- tibble::tribble(
    ~lon,  ~lat, ~polity_code,    ~cell_area_frac,
    0.251, 5.25, "ARM-1991-2025", 0.6,
    0.251, 5.25, "AFG-1919-2025", 0.4
  )
  cp <- tibble::tribble(
    ~lon,  ~lat, ~item_prod_code, ~crop_area_ha,
    0.249, 5.25, 15L,             100,
    0.249, 5.25, 27L,             50
  )
  ca <- whep:::.ci_crop_area(list(country_grid = cg, crop_patterns = cp))
  testthat::expect_identical(typeof(ca$item_prod_code), "character")
  by_item <- dplyr::summarise(
    ca,
    total_ha = sum(.data$crop_area_ha),
    .by = "item_prod_code"
  ) |>
    dplyr::arrange(.data$item_prod_code)
  testthat::expect_equal(by_item$total_ha, c(100, 50))

  # Static area_code country_grid also resolves cleanly.
  cg_ac <- tibble::tibble(
    lon = 0.25,
    lat = 5.25,
    area_code = 1L,
    cell_area_frac = 0.5
  )
  ca_ac <- whep:::.ci_crop_area(list(
    country_grid = cg_ac,
    crop_patterns = cp[1L, ]
  ))
  testthat::expect_true("polity_code" %in% names(ca_ac))
  testthat::expect_equal(ca_ac$crop_area_ha, 50)
})

testthat::test_that(".ci_scale_part and .ci_scale_part_cn handle identity, zero, and partial NA N", {
  h <- whep:::.sci_humification_lookup(whep::residue_humification)
  base_part <- tibble::tibble(
    residue_c_mgc_ha_yr = 1.2,
    root_c_mgc_ha_yr = 0.8,
    weed_c_mgc_ha_yr = 0.1,
    manure_c_mgc_ha_yr = 0.5,
    total_c_input_mgc_ha_yr = 2.6,
    humified_fraction = (1.2 *
      h$crop_residue +
      0.8 * h$root +
      0.1 * h$weed +
      0.5 * h$manure) /
      2.6,
    residue_n_mgn_ha_yr = 0.02,
    root_n_mgn_ha_yr = NA_real_,
    input_n_mgn_ha_yr = 0.02 + 0.5 / 12,
    input_cn = (1.2 + 0.5) / (0.02 + 0.5 / 12)
  )

  # Factor 1 is an exact identity no-op that still stamps method_regime_cn.
  noop <- whep:::.ci_scale_part(base_part, 1, 1, h)
  testthat::expect_identical(noop$total_c_input_mgc_ha_yr, 2.6)
  testthat::expect_identical(noop$input_cn, base_part$input_cn)
  testthat::expect_identical(noop$method_regime_cn, "part_input_cn")

  # Partial NA root N: scaling residue and root updates C:N using only residue
  # and manure (excluding the root whose N is unknown).
  sc <- whep:::.ci_scale_part(base_part, 1.5, 0.75, h)
  exp_res_c <- 1.2 * 1.5
  exp_root_c <- 0.8 * 0.75
  exp_tot <- exp_res_c + exp_root_c + 0.1 + 0.5
  exp_hf <- (exp_res_c *
    h$crop_residue +
    exp_root_c * h$root +
    0.1 * h$weed +
    0.5 * h$manure) /
    exp_tot
  exp_n <- 0.02 * 1.5 + 0.5 / 12
  exp_cn <- (exp_res_c + 0.5) / exp_n
  testthat::expect_equal(sc$total_c_input_mgc_ha_yr, exp_tot, tolerance = 1e-12)
  testthat::expect_equal(sc$humified_fraction, exp_hf, tolerance = 1e-12)
  testthat::expect_equal(sc$input_n_mgn_ha_yr, exp_n, tolerance = 1e-12)
  testthat::expect_equal(sc$input_cn, exp_cn, tolerance = 1e-12)
  testthat::expect_true(is.na(sc$root_n_mgn_ha_yr))

  # Zero new total C and zero new input N avoid NaN/Inf.
  no_wm <- tibble::tibble(
    residue_c_mgc_ha_yr = 1.2,
    root_c_mgc_ha_yr = 0.8,
    total_c_input_mgc_ha_yr = 2.0,
    humified_fraction = 0.25,
    residue_n_mgn_ha_yr = 0.02,
    root_n_mgn_ha_yr = 0.01,
    input_n_mgn_ha_yr = 0.03,
    input_cn = 2.0 / 0.03
  )
  z <- whep:::.ci_scale_part(no_wm, 0, 0, h)
  testthat::expect_equal(z$total_c_input_mgc_ha_yr, 0)
  testthat::expect_equal(z$humified_fraction, 0.25)
  testthat::expect_equal(z$input_n_mgn_ha_yr, 0)
  testthat::expect_true(is.na(z$input_cn))
})

testthat::test_that(".ci_attach_land_use_area sums duplicate LU rows and preserves cropland area", {
  x <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~year, ~land_use,   ~c_input_mgc_ha_yr,
    ~humified_fraction, ~class_area_ha, ~method_c_input,
    0.25, 40.25, "ESP-1800-2025", 2010L, "cropland",  3.0, 0.20, 40,       "c",
    0.25, 40.25, "ESP-1800-2025", 2010L, "grassland", 4.0, 0.12, NA_real_, "g",
    0.75, 40.25, "ESP-1800-2025", 2010L, "grassland", 2.0, 0.12, NA_real_, "g"
  )
  # Split cell 0.25 grassland area (90 ha) into two rows and use mixed case.
  lu <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~year, ~land_use,   ~area_ha,
    0.25, 40.25, "ESP-1800-2025", 2010L, "CROPLAND",  999,
    0.25, 40.25, "ESP-1800-2025", 2010L, "Grassland", 55,
    0.25, 40.25, "ESP-1800-2025", 2010L, "grassland", 35,
    0.75, 40.25, "ESP-1800-2025", 2010L, "GRASSLAND", 10
  )
  att <- whep:::.ci_attach_land_use_area(x, lu)
  testthat::expect_equal(att$class_area_ha, c(40, 90, 10))
  pol <- whep:::.ci_finalise(x, resolution = "polity", land_use = lu)
  testthat::expect_equal(
    pol$c_input_mgc_ha_yr[pol$land_use == "grassland"],
    (4.0 * 90 + 2.0 * 10) / 100
  )
})

# -- Edge cases: 0-row, NA/clamping, duplicates, argument validation ----------

testthat::test_that("0-row inputs preserve schemas across grid, polity, and helper paths", {
  empty_crop <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    item_prod_code = character(),
    year = integer(),
    total_c_input_mgc_ha_yr = numeric(),
    humified_fraction = numeric(),
    method_c_input = character(),
    crop_area_ha = numeric()
  )
  empty_area <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    item_prod_code = character(),
    year = integer(),
    crop_area_ha = numeric()
  )
  empty_gn <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    year = integer(),
    land_use = character(),
    c_input_mgc_ha_yr = numeric(),
    humified_fraction = numeric(),
    method_c_input = character()
  )
  empty_sh <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    item_prod_code = character(),
    year = integer(),
    irrigated_share = numeric()
  )
  empty_lu <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    year = integer(),
    land_use = character(),
    area_ha = numeric()
  )

  # Both empty: grid & polity, renormalised & static, with empty land_use.
  for (basis in c("renormalised", "static")) {
    for (res in c("grid", "polity")) {
      out <- whep::build_carbon_inputs(
        resolution = res,
        density_basis = basis,
        crop_groups = list(method = "none"),
        data = list(
          cropland = empty_crop,
          crop_area = empty_area,
          grass_natural = empty_gn,
          land_use = empty_lu
        )
      )
      testthat::expect_s3_class(out, "tbl_df")
      testthat::expect_identical(nrow(out), 0L)
      testthat::expect_true(all(
        c("polity_code", "year", "land_use", "c_input_mgc_ha_yr") %in%
          names(out)
      ))
      testthat::expect_identical(identical(res, "grid"), "lon" %in% names(out))
    }
  }

  # 0-row cropland with 0-row shares under rotation_groups (area & yield split).
  for (reg in c("area_split", "yield_split")) {
    out <- whep::build_carbon_inputs(
      resolution = "grid",
      crop_groups = list(method = "rotation_groups", regime = reg),
      data = list(
        cropland = empty_crop,
        grass_natural = empty_gn,
        crop_regime_share = empty_sh
      )
    )
    testthat::expect_identical(nrow(out), 0L)
  }

  # One side empty, the other populated.
  d <- .ci_inv_data()
  only_gn <- whep::build_carbon_inputs(
    resolution = "grid",
    crop_groups = list(method = "none"),
    data = list(cropland = empty_crop, grass_natural = d$grass_natural)
  )
  testthat::expect_identical(nrow(only_gn), nrow(d$grass_natural))
  testthat::expect_false("cropland" %in% only_gn$land_use)

  only_crop <- whep::build_carbon_inputs(
    resolution = "grid",
    crop_groups = list(method = "none"),
    data = list(cropland = d$cropland, grass_natural = empty_gn)
  )
  testthat::expect_true(all(only_crop$land_use == "cropland"))

  # Direct helper 0-row checks.
  empty_items <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    item_prod_code = character(),
    year = integer(),
    crop_area_ha = numeric(),
    irrigated_share = numeric(),
    method_regime_split = character(),
    yield_mean = numeric(),
    regime_ratio = numeric(),
    residue_factor_rainfed = numeric(),
    root_factor_rainfed = numeric(),
    method_residue_regime_rainfed = character(),
    residue_factor_irrigated = numeric(),
    root_factor_irrigated = numeric(),
    method_residue_regime_irrigated = character()
  )
  pf0 <- whep:::.ci_part_factors(empty_items)
  testthat::expect_identical(nrow(pf0), 0L)
  rp0 <- whep:::.ci_regime_part(
    empty_items,
    FALSE,
    whep:::.sci_humification_lookup(whep::residue_humification)
  )
  testthat::expect_identical(nrow(rp0), 0L)
  testthat::expect_true(all(
    c("irrigated", "crop_area_ha", "method_regime_cn") %in% names(rp0)
  ))
  # .ci_shares_for_years passes through a table without a year column.
  no_yr <- tibble::tibble(lon = 0.25, irrigated_share = 0.5)
  testthat::expect_identical(whep:::.ci_shares_for_years(no_yr, 2010L), no_yr)
})

testthat::test_that(".ci_regime_items clamps out-of-range shares and flags NA/NaN as no_regime_share", {
  cropland <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha,
    ~total_c_input_mgc_ha_yr, ~humified_fraction, ~method_c_input,
    0.25, 40.25, "ESP-1800-2025", "15", 2010L, 40, 2.0, 0.2, "m",
    0.75, 40.25, "ESP-1800-2025", "15", 2010L, 40, 2.0, 0.2, "m",
    1.25, 40.25, "ESP-1800-2025", "15", 2010L, 40, 2.0, 0.2, "m",
    1.75, 40.25, "ESP-1800-2025", "15", 2010L, 40, 2.0, 0.2, "m"
  )
  shares <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~year, ~irrigated_share,
    0.25, 40.25, "ESP-1800-2025", "15", 2010L, -0.25,
    0.75, 40.25, "ESP-1800-2025", "15", 2010L, 1.50,
    1.25, 40.25, "ESP-1800-2025", "15", 2010L, NA_real_,
    1.75, 40.25, "ESP-1800-2025", "15", 2010L, NaN
  )
  items <- suppressMessages(whep:::.ci_regime_items(cropland, shares))
  testthat::expect_equal(items$irrigated_share, c(0, 1, 0, 0))
  testthat::expect_identical(items$has_share, c(TRUE, TRUE, FALSE, FALSE))
  testthat::expect_identical(
    items$method_regime_split,
    c("area_split", "area_split", "no_regime_share", "no_regime_share")
  )
})

testthat::test_that(".ci_bounded_ratio handles duplicate keys identically with or without pre-built ratio", {
  rows <- tibble::tibble(
    lon = c(0.25, 0.25),
    lat = c(40.25, 40.25),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_prod_code = c("15", "15"),
    year = c(2010L, 2010L),
    crop_area_ha = c(20, 20),
    irrigated_share = c(0.25, 0.25)
  )
  ratio <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    year = 2010L,
    ratio_unbounded = 1.8
  )
  prod <- tibble::tibble(
    year = rep(2010L, 6L),
    polity_code = rep(
      c("ESP-1800-2025", "FRA-1945-2025", "MAR-1956-2025"),
      each = 2L
    ),
    item_prod_code = 15L,
    unit = rep(c("tonnes", "ha"), 3L),
    value = c(160, 40, 1200, 100, 80, 100)
  )
  reg_with <- whep:::.ci_regime_context(
    list(regime_ratio = ratio, regime_production = prod),
    2010L,
    whep:::.ci_group_config()
  )
  reg_null <- whep:::.ci_regime_context(
    list(regime_ratio = NULL, regime_production = prod),
    2010L,
    whep:::.ci_group_config()
  )
  testthat::local_mocked_bindings(
    build_regime_yield_ratio = function(...) ratio,
    .package = "whep"
  )
  res_with <- whep:::.ci_bounded_ratio(rows, reg_with)
  res_null <- whep:::.ci_bounded_ratio(rows, reg_null)
  testthat::expect_identical(res_with, res_null)
  testthat::expect_equal(res_with$ratio, c(1.8, 1.8))
  testthat::expect_identical(
    res_with$method_regime_split,
    c("yield_ratio", "yield_ratio")
  )
})

testthat::test_that("build_carbon_inputs rejects invalid arguments, unknown items, negative area, and dup ratios", {
  testthat::expect_error(
    whep::build_carbon_inputs(resolution = "country", example = TRUE),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_inputs(method_grazing = "other", example = TRUE),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_inputs(method_unspatialized = "other", example = TRUE),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_inputs(method_crop_weights = "other", example = TRUE),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_inputs(
      method_manure_placement = "other",
      example = TRUE
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_inputs(
      crop_groups = list(irrigation = "other"),
      example = TRUE
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_inputs(
      crop_groups = list(bogus_key = TRUE),
      example = TRUE
    ),
    "Unknown"
  )

  # Unclassified item_prod_code aborts loudly under rotation_groups.
  d <- .ci_inv_data()
  d_unk <- d
  d_unk$cropland$item_prod_code[1L] <- "999999"
  testthat::expect_error(
    suppressMessages(whep::build_carbon_inputs(
      data = d_unk,
      crop_groups = list(method = "rotation_groups", regime = "area_split")
    )),
    "Herb_Woody"
  )

  # Negative crop_area_ha under yield_split aborts in split_regime_yield().
  d_neg <- d
  d_neg$cropland$crop_area_ha[1L] <- -10
  testthat::expect_error(
    suppressMessages(whep::build_carbon_inputs(
      data = d_neg,
      crop_groups = list(method = "rotation_groups", regime = "yield_split")
    )),
    class = "whep_regime_yield_columns"
  )

  # Duplicate regime_ratio keys abort on many-to-one join contract.
  d_dup <- d
  d_dup$regime_ratio <- dplyr::bind_rows(d$regime_ratio, d$regime_ratio[1L, ])
  testthat::expect_error(
    suppressMessages(whep::build_carbon_inputs(
      data = d_dup,
      crop_groups = list(method = "rotation_groups", regime = "yield_split")
    )),
    class = "dplyr_error_join_relationship_many_to_one"
  )
})

# -- Multi-stamp & polity rule-union equivalence across all internal branches -

testthat::test_that(".ci_collapse_class_dt stamp plans match .nb_method_stamp across k = 0..30", {
  for (k in c(0L, 1L, 2L, 3L, 8L, 9L, 30L)) {
    n <- max(k, 2L)
    stamps <- if (k == 0L) {
      rep(NA_character_, n)
    } else if (k == 1L) {
      c("r_01", NA_character_)
    } else {
      sprintf("r_%02d", seq_len(k))
    }
    joined <- tibble::tibble(
      lon = c(rep(0.25, n), 0.75),
      lat = rep(40.25, n + 1L),
      polity_code = c(rep("ESP-1800-2025", n), NA_character_),
      year = rep(2015L, n + 1L),
      land_use = rep("cropland_rainfed_herbaceous", n + 1L),
      total_c_input_mgc_ha_yr = rep(2.0, n + 1L),
      humified_fraction = rep(0.2, n + 1L),
      input_cn = rep(25, n + 1L),
      crop_area_ha = c(rep(10, n), 0),
      method_c_input = rep("m", n + 1L),
      method_unspatialized = rep("u", n + 1L),
      method_crop_weights = rep("w", n + 1L),
      method_regime = rep("r", n + 1L),
      method_regime_split = c(stamps, NA_character_),
      method_residue_regime = c(rev(stamps), NA_character_),
      method_regime_cn = rep("crop_input_cn", n + 1L),
      method_manure_placement = rep("mp", n + 1L)
    )
    out <- whep:::.ci_collapse_class_dt(joined, "renormalised", "known_crops")
    esp <- out[!is.na(out$polity_code), ]
    na_row <- out[is.na(out$polity_code), ]
    expected <- whep:::.nb_method_stamp(stamps)
    testthat::expect_identical(esp$method_regime_split, expected)
    testthat::expect_identical(esp$method_residue_regime, expected)
    testthat::expect_true(is.na(na_row$method_regime_split))
    testthat::expect_equal(na_row$c_input_mgc_ha_yr, 2.0)
  }
})

testthat::test_that(".scip_ci_finalise_polity rule union matches .nb_method_stamp across 0..35 tokens", {
  for (n_tok in c(0L, 1L, 5L, 12L, 15L, 35L)) {
    toks <- if (n_tok == 0L) {
      character(0L)
    } else {
      sprintf("t_%02d", seq_len(n_tok))
    }
    mid <- max(1L, n_tok %/% 2L)
    s1 <- if (n_tok == 0L) {
      NA_character_
    } else {
      paste(toks[seq_len(mid)], collapse = "|")
    }
    s2 <- if (n_tok == 0L) {
      NA_character_
    } else {
      paste(toks[seq.int(mid, n_tok)], collapse = "|")
    }
    s3 <- if (n_tok == 0L) NA_character_ else toks[1L]
    df <- tibble::tibble(
      lon = c(0.25, 0.75, 1.25, 1.75),
      lat = rep(40.25, 4L),
      polity_code = c(
        "ESP-1800-2025",
        "ESP-1800-2025",
        "FRA-1945-2025",
        NA_character_
      ),
      year = rep(2015L, 4L),
      land_use = rep("cropland_rainfed_herbaceous", 4L),
      c_input_mgc_ha_yr = c(2, 4, 3, 5),
      humified_fraction = c(0.1, 0.2, 0.3, 0.25),
      class_area_ha = c(10, 30, 20, 0),
      yield_split_c_share = c(0.5, 1.0, 0.0, 0.5),
      method_c_input = rep("m", 4L),
      method_regime_split = c(s1, s2, s3, NA_character_),
      method_residue_regime = rep("part_yield", 4L),
      method_regime_cn = rep("crop_input_cn", 4L)
    )
    pol <- whep:::.ci_finalise(df, resolution = "polity")
    esp <- pol[!is.na(pol$polity_code) & pol$polity_code == "ESP-1800-2025", ]
    fra <- pol[!is.na(pol$polity_code) & pol$polity_code == "FRA-1945-2025", ]
    na_p <- pol[is.na(pol$polity_code), ]
    testthat::expect_identical(
      esp$method_regime_split,
      whep:::.nb_method_stamp(toks)
    )
    testthat::expect_identical(fra$method_regime_split, s3)
    testthat::expect_true(is.na(na_p$method_regime_split))
    testthat::expect_equal(na_p$c_input_mgc_ha_yr, 5)
  }
})

# -- data.table immutability, no selfref leak, restricted provenance, mocks ---

testthat::test_that("data.table inputs are not mutated and output has no .internal.selfref", {
  d <- .ci_inv_data()
  dt_sh <- data.table::as.data.table(d$crop_regime_share)
  dt_rr <- data.table::as.data.table(d$regime_ratio)
  dt_pr <- data.table::as.data.table(d$regime_production)
  dt_lu <- data.table::as.data.table(d$land_use)
  dt_gn <- data.table::as.data.table(d$grass_natural)
  dt_crop <- data.table::as.data.table(d$cropland)

  snaps <- list(
    sh = data.table::copy(dt_sh),
    rr = data.table::copy(dt_rr),
    pr = data.table::copy(dt_pr),
    lu = data.table::copy(dt_lu),
    gn = data.table::copy(dt_gn),
    crop = data.table::copy(dt_crop)
  )

  for (res in c("grid", "polity")) {
    out <- suppressMessages(whep::build_carbon_inputs(
      resolution = res,
      crop_groups = list(method = "rotation_groups", regime = "yield_split"),
      data = list(
        cropland = dt_crop,
        grass_natural = dt_gn,
        land_use = dt_lu,
        crop_regime_share = dt_sh,
        regime_ratio = dt_rr,
        regime_production = dt_pr
      )
    ))
    testthat::expect_s3_class(out, "tbl_df")
    testthat::expect_false(data.table::is.data.table(out))
    testthat::expect_null(attr(out, ".internal.selfref"))
  }

  testthat::expect_identical(dt_sh, snaps$sh)
  testthat::expect_identical(dt_rr, snaps$rr)
  testthat::expect_identical(dt_pr, snaps$pr)
  testthat::expect_identical(dt_lu, snaps$lu)
  testthat::expect_identical(dt_gn, snaps$gn)
  testthat::expect_identical(dt_crop, snaps$crop)

  # area_code-keyed data.table inputs also convert cleanly without mutation.
  dt_ac <- data.table::as.data.table(.ci_cropland_fixture())
  dt_gn_ac <- data.table::as.data.table(.ci_grass_natural_fixture())
  snap_ac <- data.table::copy(dt_ac)
  snap_gn_ac <- data.table::copy(dt_gn_ac)
  out_ac <- whep::build_carbon_inputs(
    resolution = "grid",
    crop_groups = list(method = "none"),
    data = list(cropland = dt_ac, grass_natural = dt_gn_ac)
  )
  testthat::expect_s3_class(out_ac, "tbl_df")
  testthat::expect_null(attr(out_ac, ".internal.selfref"))
  testthat::expect_identical(dt_ac, snap_ac)
  testthat::expect_identical(dt_gn_ac, snap_gn_ac)

  # .ci_national_yield does not mutate a data.table input or leak selfref.
  ny <- whep:::.ci_national_yield(dt_pr, years = 2010L)
  testthat::expect_s3_class(ny, "tbl_df")
  testthat::expect_null(attr(ny, ".internal.selfref"))
  testthat::expect_identical(dt_pr, snaps$pr)
})

testthat::test_that("whep_restricted_tbl provenance propagates from every input slot and builder", {
  d <- .ci_inv_data()
  r_flag <- whep:::.mark_access(tibble::tibble(x = 1), "restricted")

  # Baseline public inputs are not falsely marked restricted.
  pub <- suppressMessages(whep::build_carbon_inputs(
    resolution = "polity",
    data = d
  ))
  testthat::expect_false(identical(whep::whep_data_access(pub), "restricted"))

  # Marking any supplied input table restricted propagates at grid & polity.
  slots <- c(
    "cropland",
    "grass_natural",
    "land_use",
    "crop_regime_share",
    "regime_ratio",
    "regime_production"
  )
  for (nm in slots) {
    d_r <- d
    d_r[[nm]] <- whep::whep_carry_access(d_r[[nm]], r_flag)
    for (res in c("grid", "polity")) {
      out <- suppressMessages(whep::build_carbon_inputs(
        resolution = res,
        data = d_r
      ))
      testthat::expect_identical(whep::whep_data_access(out), "restricted")
      testthat::expect_s3_class(out, "whep_restricted_tbl")
    }
  }

  # Restricted crop_area propagates under density_basis = "static".
  d_ca <- d
  d_ca$crop_area <- whep::whep_carry_access(d_ca$crop_area, r_flag)
  out_ca <- whep::build_carbon_inputs(
    resolution = "grid",
    density_basis = "static",
    crop_groups = list(method = "none"),
    data = d_ca
  )
  testthat::expect_identical(whep::whep_data_access(out_ca), "restricted")

  # Restricted whep_restricted_dt input also propagates to whep_restricted_tbl.
  d_dt <- d
  d_dt$land_use <- whep::whep_carry_access(
    data.table::as.data.table(d$land_use),
    r_flag
  )
  out_dt <- suppressMessages(whep::build_carbon_inputs(
    resolution = "polity",
    data = d_dt
  ))
  testthat::expect_identical(whep::whep_data_access(out_dt), "restricted")
  testthat::expect_null(attr(out_dt, ".internal.selfref"))

  # Restricted output from default grass_natural builder propagates.
  gn_r <- whep::whep_carry_access(d$grass_natural, r_flag)
  testthat::local_mocked_bindings(
    build_grass_natural_carbon_inputs = function(...) gn_r,
    .package = "whep"
  )
  d_no_gn <- d
  d_no_gn$grass_natural <- NULL
  out_gn <- whep::build_carbon_inputs(
    resolution = "polity",
    crop_groups = list(method = "none"),
    data = d_no_gn
  )
  testthat::expect_identical(whep::whep_data_access(out_gn), "restricted")
})

testthat::test_that("default builders and internal caches delegate offline without redundant reads", {
  d <- .ci_inv_data()
  spy <- new.env(parent = emptyenv())
  spy$gn_args <- NULL
  spy$sci_args <- NULL
  spy$cg_calls <- 0L
  spy$cp_calls <- 0L
  spy$prod_calls <- 0L
  spy$eng_calls <- 0L

  cg_fx <- tibble::tibble(
    lon = c(0.25, 0.75, 2.25),
    lat = c(40.25, 40.25, 46.25),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025", "FRA-1945-2025"),
    cell_area_frac = c(1, 1, 1)
  )
  cp_fx <- d$cropland |>
    dplyr::filter(.data$year == 2010L) |>
    dplyr::select("lon", "lat", "item_prod_code", "crop_area_ha")

  testthat::local_mocked_bindings(
    build_grass_natural_carbon_inputs = function(
      data,
      years,
      method_grazing,
      ...
    ) {
      spy$gn_args <- list(years = years, method_grazing = method_grazing)
      d$grass_natural
    },
    .sci_build = function(
      resolution,
      data,
      years,
      reduce = NULL,
      method = "fodder_pattern",
      weights = "spatialized",
      manure = "livestock",
      residue_anchor = "ensemble"
    ) {
      spy$sci_args <- list(
        resolution = resolution,
        years = years,
        method = method,
        weights = weights,
        manure = manure,
        residue_anchor = residue_anchor
      )
      reduce(d$cropland)
    },
    .sci_read_country_grid = function(...) {
      spy$cg_calls <- spy$cg_calls + 1L
      cg_fx
    },
    .sci_read_crop_patterns = function(...) {
      spy$cp_calls <- spy$cp_calls + 1L
      cp_fx
    },
    get_primary_production = function(years = NULL, ...) {
      spy$prod_calls <- spy$prod_calls + 1L
      d$regime_production
    },
    .sci_engine_crops = function(years, country_grid, engine_inputs = NULL) {
      spy$eng_calls <- spy$eng_calls + 1L
      tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        polity_code = "ESP-1800-2025",
        item_prod_code = "15",
        year = years,
        rainfed_ha = 30,
        irrigated_ha = 10
      )
    },
    .package = "whep"
  )

  # Delegating both cropland and grass_natural builders plus static crop_area.
  out <- whep::build_carbon_inputs(
    resolution = "grid",
    years = 2010:2011,
    density_basis = "static",
    method_grazing = "lpjml",
    method_unspatialized = "drop",
    method_crop_weights = "static",
    method_manure_placement = "crop_area",
    crop_groups = list(method = "none", residue_anchor = "cbs_anchored"),
    data = list()
  )
  testthat::expect_identical(spy$gn_args$years, 2010:2011)
  testthat::expect_identical(spy$gn_args$method_grazing, "lpjml")
  testthat::expect_identical(spy$sci_args$method, "drop")
  testthat::expect_identical(spy$sci_args$weights, "static")
  testthat::expect_identical(spy$sci_args$manure, "crop_area")
  testthat::expect_identical(spy$sci_args$residue_anchor, "cbs_anchored")
  testthat::expect_identical(spy$cg_calls, 1L)
  testthat::expect_identical(spy$cp_calls, 1L)
  testthat::expect_gt(nrow(out), 0L)

  # .ci_cached_national_yield reads get_primary_production() once across years.
  reg <- whep:::.ci_regime_context(list(), 2010:2011, whep:::.ci_group_config())
  y1 <- whep:::.ci_cached_national_yield(reg, 2010L)
  y2 <- whep:::.ci_cached_national_yield(reg, 2011L)
  testthat::expect_identical(spy$prod_calls, 1L)
  testthat::expect_true(all(y1$year == 2010L))
  testthat::expect_true(all(y2$year == 2011L))

  # .ci_regime_shares caches country_grid across repeated year calls.
  spy$cg_calls <- 0L
  share_cache <- new.env(parent = emptyenv())
  cfg <- whep:::.ci_group_config(list(method = "rotation_groups"))
  s1 <- whep:::.ci_regime_shares(list(), 2010L, cfg, share_cache = share_cache)
  s2 <- whep:::.ci_regime_shares(list(), 2011L, cfg, share_cache = share_cache)
  testthat::expect_identical(spy$cg_calls, 1L)
  testthat::expect_identical(spy$eng_calls, 2L)
  testthat::expect_equal(s1$irrigated_share, 0.25)
  testthat::expect_equal(s2$irrigated_share, 0.25)
})

# -- Regression tests for 16 mechanical bugs (Refs #2177) ---------------------

testthat::test_that("irrigation = none beats data$crop_regime_share", {
  c1 <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    year = 2000L,
    total_c_input_mgc_ha_yr = 3.0,
    humified_fraction = 0.2,
    method_c_input = "humified_weighted",
    crop_area_ha = 40
  )
  g1 <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = "grassland",
    c_input_mgc_ha_yr = 1.0,
    humified_fraction = 0.12,
    method_c_input = "g"
  )
  sh <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    year = 2000L,
    irrigated_share = 0.5
  )
  cfg <- list(
    method = "rotation_groups",
    irrigation = "none",
    regime = "area_split"
  )
  with_sh <- suppressMessages(whep::build_carbon_inputs(
    data = list(cropland = c1, grass_natural = g1, crop_regime_share = sh),
    crop_groups = cfg
  ))
  no_sh <- suppressMessages(whep::build_carbon_inputs(
    data = list(cropland = c1, grass_natural = g1),
    crop_groups = cfg
  ))
  testthat::expect_setequal(
    with_sh$land_use,
    c("cropland_rainfed_herbaceous", "grassland")
  )
  testthat::expect_identical(with_sh, no_sh)
})

testthat::test_that("polity data.table inputs work cleanly", {
  dt_c <- data.table::data.table(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    year = 2000L,
    total_c_input_mgc_ha_yr = 3.0,
    humified_fraction = 0.2,
    method_c_input = "humified_weighted",
    crop_area_ha = 30
  )
  dt_ca <- data.table::data.table(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    crop_area_ha = 30
  )
  dt_g <- data.table::data.table(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = "grassland",
    c_input_mgc_ha_yr = 4.0,
    humified_fraction = 0.12,
    method_c_input = "lpjml"
  )
  snap_c <- data.table::copy(dt_c)
  snap_ca <- data.table::copy(dt_ca)
  snap_g <- data.table::copy(dt_g)

  for (basis in c("renormalised", "static")) {
    out <- whep::build_carbon_inputs(
      resolution = "grid",
      density_basis = basis,
      crop_groups = list(method = "none"),
      data = list(cropland = dt_c, crop_area = dt_ca, grass_natural = dt_g)
    )
    testthat::expect_s3_class(out, "tbl_df")
    testthat::expect_false(data.table::is.data.table(out))
    testthat::expect_null(attr(out, ".internal.selfref"))
    testthat::expect_identical(nrow(out), 2L)
  }

  # Direct helper calls with data.table inputs.
  wc <- whep:::.ci_weighted_cropland(dt_c, dt_ca, "static")
  testthat::expect_s3_class(wc, "tbl_df")
  testthat::expect_null(attr(wc, ".internal.selfref"))

  ec <- whep:::.scip_ensure_cols(dt_c, list(input_cn = NA_real_))
  testthat::expect_s3_class(ec, "tbl_df")
  testthat::expect_null(attr(ec, ".internal.selfref"))

  dt_fin <- data.table::data.table(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = "cropland",
    c_input_mgc_ha_yr = 3.0,
    humified_fraction = 0.2,
    class_area_ha = 30
  )
  snap_fin <- data.table::copy(dt_fin)
  fin <- whep:::.ci_finalise(dt_fin, "grid")
  testthat::expect_s3_class(fin, "tbl_df")
  testthat::expect_null(attr(fin, ".internal.selfref"))
  testthat::expect_identical(dt_fin, snap_fin)

  dt_items <- data.table::data.table(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    year = 2000L,
    crop_area_ha = 30,
    irrigated_share = 0.5,
    total_c_input_mgc_ha_yr = 3.0,
    humified_fraction = 0.2,
    residue_factor_rainfed = 1,
    root_factor_rainfed = 1,
    method_residue_regime_rainfed = "crop_density"
  )
  snap_items <- data.table::copy(dt_items)
  part <- whep:::.scip_ci_regime_part(
    dt_items,
    FALSE,
    whep:::.sci_humification_lookup(whep::residue_humification),
    whep:::.ci_regime_item_cols()
  )
  testthat::expect_s3_class(part, "tbl_df")
  testthat::expect_null(attr(part, ".internal.selfref"))
  testthat::expect_equal(part$crop_area_ha, 15)
  testthat::expect_identical(dt_items, snap_items)
  testthat::expect_identical(dt_c, snap_c)
  testthat::expect_identical(dt_ca, snap_ca)
  testthat::expect_identical(dt_g, snap_g)
})

testthat::test_that(".ci_attach_land_use_area normalizes x keys", {
  x_coord <- tibble::tibble(
    lon = c(0.2500001, 0.7500001),
    lat = c(0.25, 0.25),
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = "grassland",
    c_input_mgc_ha_yr = c(4.0, 2.0),
    humified_fraction = c(0.12, 0.12),
    method_c_input = "g"
  )
  lu_coord <- tibble::tibble(
    lon = c(0.2500001, 0.7500001),
    lat = c(0.25, 0.25),
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = "grassland",
    area_ha = c(90, 10)
  )
  att_coord <- whep:::.ci_attach_land_use_area(x_coord, lu_coord)
  testthat::expect_equal(att_coord$class_area_ha, c(90, 10))
  pol_coord <- whep:::.ci_finalise(x_coord, "polity", land_use = lu_coord)
  testthat::expect_equal(pol_coord$c_input_mgc_ha_yr, 3.8, tolerance = 1e-12)

  x_case <- dplyr::mutate(
    x_coord,
    lon = c(0.25, 0.75),
    land_use = "Grassland"
  )
  lu_case <- dplyr::mutate(
    lu_coord,
    lon = c(0.25, 0.75),
    land_use = "Grassland"
  )
  att_case <- whep:::.ci_attach_land_use_area(x_case, lu_case)
  testthat::expect_equal(att_case$class_area_ha, c(90, 10))
  pol_case <- whep:::.ci_finalise(x_case, "polity", land_use = lu_case)
  testthat::expect_equal(pol_case$c_input_mgc_ha_yr, 3.8, tolerance = 1e-12)
})

testthat::test_that(".ci_stamp_resolve handles >= 31 stamps", {
  for (k in c(31L, 32L, 35L)) {
    st <- sprintf("r_%02d", seq_len(k))
    j <- tibble::tibble(
      lon = rep(0.25, k),
      lat = rep(40.25, k),
      polity_code = rep("ESP-1978-2025", k),
      year = rep(2015L, k),
      land_use = rep("cropland_rainfed_herbaceous", k),
      total_c_input_mgc_ha_yr = rep(2, k),
      humified_fraction = rep(0.2, k),
      input_cn = rep(25, k),
      crop_area_ha = rep(10, k),
      method_c_input = rep("m", k),
      method_unspatialized = rep("u", k),
      method_crop_weights = rep("w", k),
      method_regime = rep("r", k),
      method_regime_split = st,
      method_residue_regime = rep("rr", k),
      method_regime_cn = rep("rc", k),
      method_manure_placement = rep("mp", k)
    )
    out <- whep:::.ci_collapse_class_dt(j, "renormalised", "known_crops")
    testthat::expect_identical(
      out$method_regime_split,
      whep:::.nb_method_stamp(st)
    )
  }
})

testthat::test_that(".ci_weighted_cropland static normalizes keys", {
  c1 <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    year = 2000L,
    total_c_input_mgc_ha_yr = 3.0,
    humified_fraction = 0.2,
    method_c_input = "keep_me",
    crop_area_ha = 30
  )
  # (a) integer item_prod_code on crop_area vs character on cropland.
  ca_int <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_prod_code = 15L,
    crop_area_ha = 30
  )
  out_int <- whep:::.ci_weighted_cropland(c1, ca_int, "static")
  testthat::expect_identical(nrow(out_int), 1L)
  testthat::expect_equal(out_int$crop_area_ha, 30)

  # (b) 1e-12 coordinate jitter joins cleanly.
  c_jit <- dplyr::mutate(c1, lon = 0.25 + 1e-12)
  out_jit <- whep:::.ci_weighted_cropland(c_jit, ca_int, "static")
  testthat::expect_identical(nrow(out_jit), 1L)
  testthat::expect_equal(out_jit$crop_area_ha, 30)

  # (c) colliding non-key column on crop_area does not overwrite cropland.
  ca_col <- dplyr::mutate(ca_int, method_c_input = "overwrite_attempt")
  out_col <- whep:::.ci_weighted_cropland(c1, ca_col, "static")
  testthat::expect_identical(out_col$method_c_input, "keep_me")
  testthat::expect_false("i.method_c_input" %in% names(out_col))

  # (d) duplicate keys (exact and post-rounding) abort loudly.
  ca_dup <- tibble::tibble(
    lon = c(0.25, 0.25),
    lat = c(0.25, 0.25),
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    crop_area_ha = c(30, 30)
  )
  testthat::expect_error(
    whep:::.ci_weighted_cropland(c1, ca_dup, "static"),
    class = "whep_ci_duplicate_crop_area"
  )
  ca_dup_rnd <- dplyr::mutate(ca_dup, lon = c(0.25, 0.251))
  testthat::expect_error(
    whep:::.ci_weighted_cropland(c1, ca_dup_rnd, "static"),
    class = "whep_ci_duplicate_crop_area"
  )
})

testthat::test_that(".ci_regime_items aborts on dup share keys", {
  c1 <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    year = 2000L,
    total_c_input_mgc_ha_yr = 3.0,
    humified_fraction = 0.2,
    method_c_input = "m",
    crop_area_ha = 30
  )
  sh_dup <- tibble::tibble(
    lon = c(0.25, 0.251),
    lat = c(0.25, 0.25),
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    year = 2000L,
    irrigated_share = c(0.5, 0.5)
  )
  testthat::expect_error(
    whep:::.ci_cropland_class(c1, NULL, shares = sh_dup),
    class = "whep_ci_duplicate_regime_share"
  )
})

testthat::test_that(".ci_bounded_ratio normalizes ratio keys", {
  c1 <- tibble::tibble(
    lon = 0.2500001,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    year = 2010L,
    crop_area_ha = 40,
    residue_c_mgc_ha_yr = 1.2,
    root_c_mgc_ha_yr = 0.8,
    weed_c_mgc_ha_yr = 0.1,
    manure_c_mgc_ha_yr = 0.5,
    total_c_input_mgc_ha_yr = 2.6,
    humified_fraction = 0.2,
    input_cn = 25,
    method_c_input = "humified_weighted"
  )
  sh1 <- tibble::tibble(
    lon = 0.2500001,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    year = 2010L,
    irrigated_share = 0.25
  )
  rr_chr <- tibble::tibble(
    lon = 0.2500001,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    year = 2010L,
    ratio_unbounded = 1.8
  )
  prod1 <- tibble::tibble(
    year = rep(2010L, 6L),
    polity_code = rep(
      c("ESP-1800-2025", "FRA-1945-2025", "MAR-1956-2025"),
      each = 2L
    ),
    item_prod_code = 15L,
    unit = rep(c("tonnes", "ha"), 3L),
    value = c(160, 40, 1200, 100, 80, 100)
  )
  gn1 <- tibble::tibble(
    lon = 0.2500001,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    land_use = "grassland",
    c_input_mgc_ha_yr = 1.0,
    humified_fraction = 0.12,
    method_c_input = "g"
  )
  out <- suppressMessages(whep::build_carbon_inputs(
    data = list(
      cropland = c1,
      grass_natural = gn1,
      crop_regime_share = sh1,
      regime_ratio = rr_chr,
      regime_production = prod1
    )
  ))
  crops <- out[whep:::.soc_is_cropland(out$land_use), ]
  testthat::expect_true(all(crops$method_regime_split == "yield_ratio"))
  testthat::expect_true(all(crops$yield_split_c_share == 1))
  testthat::expect_identical(unique(out$lon), 0.2500001)

  # NA year in rows with ratio_by_year populated does not crash indexing.
  rows_na <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    year = NA_integer_,
    crop_area_ha = 40,
    irrigated_share = 0.25
  )
  reg_ctx <- whep:::.ci_regime_context(
    list(regime_ratio = rr_chr, regime_production = prod1),
    2010L,
    whep:::.ci_group_config()
  )
  res_na <- whep:::.ci_bounded_ratio(rows_na, reg_ctx)
  testthat::expect_identical(res_na$method_regime_split, "area_no_production")
})

testthat::test_that("restricted provenance propagates from internal readers", {
  r_flag <- whep:::.mark_access(tibble::tibble(x = 1), "restricted")
  c1 <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    year = 2010L,
    crop_area_ha = 40,
    residue_c_mgc_ha_yr = 1.2,
    root_c_mgc_ha_yr = 0.8,
    weed_c_mgc_ha_yr = 0.1,
    manure_c_mgc_ha_yr = 0.5,
    total_c_input_mgc_ha_yr = 2.6,
    humified_fraction = 0.2,
    input_cn = 25,
    method_c_input = "humified_weighted"
  )
  gn1 <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    land_use = "grassland",
    c_input_mgc_ha_yr = 1.0,
    humified_fraction = 0.12,
    method_c_input = "g"
  )
  cg1 <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    cell_area_frac = 1
  )
  sh1 <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    year = 2010L,
    irrigated_share = 0.25
  )
  prod1 <- tibble::tibble(
    year = rep(2010L, 6L),
    polity_code = rep(
      c("ESP-1800-2025", "FRA-1945-2025", "MAR-1956-2025"),
      each = 2L
    ),
    item_prod_code = 15L,
    unit = rep(c("tonnes", "ha"), 3L),
    value = c(160, 40, 1200, 100, 80, 100)
  )
  rr1 <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    year = 2010L,
    ratio_unbounded = 1.8
  )

  # (a) Restricted .sci_read_crop_patterns() under static basis.
  cp_r <- whep::whep_carry_access(
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      item_prod_code = "15",
      crop_area_ha = 40
    ),
    r_flag
  )
  testthat::local_mocked_bindings(
    .sci_read_crop_patterns = function(...) cp_r,
    .package = "whep"
  )
  out_cp <- whep::build_carbon_inputs(
    density_basis = "static",
    crop_groups = list(method = "none"),
    data = list(cropland = c1, grass_natural = gn1, country_grid = cg1)
  )
  testthat::expect_identical(whep::whep_data_access(out_cp), "restricted")

  # (b) Restricted .sci_engine_crops() for spatialized regime shares.
  eng_r <- whep::whep_carry_access(
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      item_prod_code = "15",
      year = 2010L,
      rainfed_ha = 30,
      irrigated_ha = 10
    ),
    r_flag
  )
  testthat::local_mocked_bindings(
    .sci_engine_crops = function(...) eng_r,
    .package = "whep"
  )
  out_eng <- whep::build_carbon_inputs(
    crop_groups = list(method = "rotation_groups", regime = "area_split"),
    data = list(cropland = c1, grass_natural = gn1, country_grid = cg1)
  )
  testthat::expect_identical(whep::whep_data_access(out_eng), "restricted")

  # (c) Restricted build_regime_yield_ratio() under yield_split.
  rr_r <- whep::whep_carry_access(rr1, r_flag)
  testthat::local_mocked_bindings(
    build_regime_yield_ratio = function(...) rr_r,
    .package = "whep"
  )
  out_rr <- whep::build_carbon_inputs(
    crop_groups = list(method = "rotation_groups", regime = "yield_split"),
    data = list(
      cropland = c1,
      grass_natural = gn1,
      crop_regime_share = sh1,
      regime_production = prod1
    )
  )
  testthat::expect_identical(whep::whep_data_access(out_rr), "restricted")

  # (d) Restricted get_primary_production() under yield_split.
  prod_r <- whep::whep_carry_access(prod1, r_flag)
  testthat::local_mocked_bindings(
    get_primary_production = function(...) prod_r,
    .package = "whep"
  )
  out_pr <- whep::build_carbon_inputs(
    crop_groups = list(method = "rotation_groups", regime = "yield_split"),
    data = list(
      cropland = c1,
      grass_natural = gn1,
      crop_regime_share = sh1,
      regime_ratio = rr1
    )
  )
  testthat::expect_identical(whep::whep_data_access(out_pr), "restricted")

  # (e) Restricted .sci_read_country_grid() propagates via regime shares.
  cg_r <- whep::whep_carry_access(cg1, r_flag)
  eng_pub <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    year = 2010L,
    rainfed_ha = 30,
    irrigated_ha = 10
  )
  testthat::local_mocked_bindings(
    .sci_read_country_grid = function(...) cg_r,
    .sci_engine_crops = function(...) eng_pub,
    .package = "whep"
  )
  out_cg <- whep::build_carbon_inputs(
    crop_groups = list(method = "rotation_groups", regime = "area_split"),
    data = list(cropland = c1, grass_natural = gn1)
  )
  testthat::expect_identical(whep::whep_data_access(out_cg), "restricted")
})

testthat::test_that(".ci_group_config rejects bad crop_groups", {
  testthat::expect_error(
    whep:::.ci_group_config(list("none")),
    class = "whep_ci_crop_groups_invalid"
  )
  testthat::expect_error(
    whep:::.ci_group_config(list(method = "none", "bogus")),
    class = "whep_ci_crop_groups_invalid"
  )
  testthat::expect_error(
    whep:::.ci_group_config("none"),
    class = "whep_ci_crop_groups_invalid"
  )
  testthat::expect_error(
    whep:::.ci_group_config(NULL),
    class = "whep_ci_crop_groups_invalid"
  )
  testthat::expect_error(
    whep:::.ci_group_config(tibble::tibble(method = "none")),
    class = "whep_ci_crop_groups_invalid"
  )
})

testthat::test_that("0-row cropland short-circuits share readers", {
  empty_crop <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    item_prod_code = character(),
    year = integer(),
    total_c_input_mgc_ha_yr = numeric(),
    humified_fraction = numeric(),
    method_c_input = character(),
    crop_area_ha = numeric()
  )
  empty_gn <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    year = integer(),
    land_use = character(),
    c_input_mgc_ha_yr = numeric(),
    humified_fraction = numeric(),
    method_c_input = character()
  )
  testthat::local_mocked_bindings(
    .sci_read_country_grid = function(...) {
      rlang::abort("should not read country_grid for 0-row cropland")
    },
    .sci_engine_crops = function(...) {
      rlang::abort("should not run engine for 0-row cropland")
    },
    .package = "whep"
  )
  out <- whep::build_carbon_inputs(
    resolution = "grid",
    crop_groups = list(method = "rotation_groups", regime = "yield_split"),
    data = list(cropland = empty_crop, grass_natural = empty_gn)
  )
  testthat::expect_identical(nrow(out), 0L)
  testthat::expect_true("group_area_ha" %in% names(out))
  testthat::expect_identical(typeof(out$group_area_ha), "double")

  # Direct .ci_regime_shares() with empty years also short-circuits.
  sh0 <- whep:::.ci_regime_shares(
    list(),
    integer(0L),
    whep:::.ci_group_config()
  )
  testthat::expect_identical(nrow(sh0), 0L)

  # Direct .ci_finalise() on grouped cropland without class_area_ha sets NA.
  df_no_ca <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = "cropland_rainfed_herbaceous",
    c_input_mgc_ha_yr = 2.0,
    humified_fraction = 0.2,
    method_c_input = "humified_weighted_rotation_groups"
  )
  testthat::expect_no_warning(
    fin_no_ca <- whep:::.ci_finalise(df_no_ca, "grid")
  )
  testthat::expect_true("group_area_ha" %in% names(fin_no_ca))
  testthat::expect_true(is.na(fin_no_ca$group_area_ha))
})

testthat::test_that("pipe-only and empty regime stamps resolve NA", {
  # Bug 12: pipe-only "||" does not inherit another polity's single token.
  df <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(40.25, 40.25),
    polity_code = c("ESP-1978-2025", "FRA-1945-2025"),
    year = c(2015L, 2015L),
    land_use = rep("cropland_rainfed_herbaceous", 2L),
    c_input_mgc_ha_yr = c(2.0, 3.0),
    humified_fraction = c(0.2, 0.2),
    class_area_ha = c(10, 10),
    yield_split_c_share = c(0.5, 0.5),
    method_c_input = c("m", "m"),
    method_regime_split = c("yield_ratio", "||"),
    method_residue_regime = c("part_yield", "part_yield"),
    method_regime_cn = c("crop_input_cn", "crop_input_cn")
  )
  pol <- whep:::.ci_finalise(df, "polity")
  testthat::expect_identical(
    pol$method_regime_split[pol$polity_code == "ESP-1978-2025"],
    "yield_ratio"
  )
  testthat::expect_true(
    is.na(pol$method_regime_split[pol$polity_code == "FRA-1945-2025"])
  )

  # Bug 13: empty string "" gives NA yield_split_c_share matching NA stamp.
  j_empty <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1978-2025",
    year = 2015L,
    land_use = "cropland_rainfed_herbaceous",
    total_c_input_mgc_ha_yr = 2.0,
    humified_fraction = 0.2,
    input_cn = 25,
    crop_area_ha = 10,
    method_c_input = "m",
    method_unspatialized = "u",
    method_crop_weights = "w",
    method_regime = "r",
    method_regime_split = "",
    method_residue_regime = "",
    method_regime_cn = "",
    method_manure_placement = "mp"
  )
  out_e <- whep:::.ci_collapse_class_dt(j_empty, "renormalised", "known_crops")
  testthat::expect_true(is.na(out_e$method_regime_split))
  testthat::expect_true(is.na(out_e$yield_split_c_share))
})

testthat::test_that("non-finite regime yields exclude NaN factors", {
  prod_inf <- tibble::tibble(
    year = rep(2010L, 4L),
    polity_code = c(
      "ESP-1800-2025",
      "ESP-1800-2025",
      "FRA-1945-2025",
      "FRA-1945-2025"
    ),
    item_prod_code = 15L,
    unit = c("tonnes", "ha", "tonnes", "ha"),
    value = c(Inf, 40, 800, 100)
  )
  ny <- whep:::.ci_national_yield(prod_inf, years = 2010L)
  testthat::expect_identical(ny$polity_code, "FRA-1945-2025")
  testthat::expect_true(all(is.finite(ny$yield_t_ha)))

  c1 <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    year = 2010L,
    crop_area_ha = 40,
    residue_c_mgc_ha_yr = 1.2,
    root_c_mgc_ha_yr = 0.8,
    weed_c_mgc_ha_yr = 0.1,
    manure_c_mgc_ha_yr = 0.5,
    total_c_input_mgc_ha_yr = 2.6,
    humified_fraction = 0.2,
    input_cn = 25,
    method_c_input = "humified_weighted"
  )
  gn1 <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    land_use = "grassland",
    c_input_mgc_ha_yr = 1.0,
    humified_fraction = 0.12,
    method_c_input = "g"
  )
  sh1 <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    year = 2010L,
    irrigated_share = 0.25
  )
  rr1 <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    year = 2010L,
    ratio_unbounded = 1.8
  )
  out <- suppressMessages(whep::build_carbon_inputs(
    data = list(
      cropland = c1,
      grass_natural = gn1,
      crop_regime_share = sh1,
      regime_ratio = rr1,
      regime_production = prod_inf
    )
  ))
  crops <- out[whep:::.soc_is_cropland(out$land_use), ]
  testthat::expect_true(all(crops$method_regime_split == "area_no_production"))
  testthat::expect_true(all(crops$method_residue_regime == "crop_density"))

  # Wholly irrigated crop (irrigated_share = 1) with Inf production also
  # falls back to area_no_production rather than emitting NaN factors.
  sh_full <- dplyr::mutate(sh1, irrigated_share = 1)
  out_full <- suppressMessages(whep::build_carbon_inputs(
    data = list(
      cropland = c1,
      grass_natural = gn1,
      crop_regime_share = sh_full,
      regime_ratio = rr1,
      regime_production = prod_inf
    )
  ))
  crops_full <- out_full[whep:::.soc_is_cropland(out_full$land_use), ]
  testthat::expect_true(
    all(crops_full$method_regime_split == "area_no_production")
  )
  testthat::expect_true(
    all(crops_full$method_residue_regime == "crop_density")
  )

  # Direct .ci_scale_part() does not silently ignore NaN factors as identity.
  h <- whep:::.sci_humification_lookup(whep::residue_humification)
  sc_nan <- whep:::.ci_scale_part(c1, NaN, NaN, h)
  testthat::expect_true(is.na(sc_nan$total_c_input_mgc_ha_yr))
})

testthat::test_that("zero-weight NA or Inf rows do not poison", {
  j <- tibble::tibble(
    lon = c(0.25, 0.25),
    lat = c(0.25, 0.25),
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = "cropland",
    total_c_input_mgc_ha_yr = c(Inf, 2.0),
    humified_fraction = c(0.2, 0.2),
    input_cn = c(25, 25),
    crop_area_ha = c(0, 10),
    method_c_input = "m",
    method_unspatialized = NA_character_,
    method_crop_weights = NA_character_,
    method_regime = NA_character_,
    method_regime_split = c("no_ratio", "yield_ratio"),
    method_residue_regime = NA_character_,
    method_regime_cn = NA_character_,
    method_manure_placement = NA_character_
  )
  cls <- whep:::.ci_collapse_class_dt(j, "renormalised", "known_crops")
  testthat::expect_equal(cls$c_input_mgc_ha_yr, 2.0)
  testthat::expect_equal(cls$humified_fraction, 0.2)
  testthat::expect_equal(cls$input_cn, 25)
  testthat::expect_equal(cls$yield_split_c_share, 1.0)

  # Zero-weight Inf input_cn under require_all does not emit NaN.
  j_req <- dplyr::mutate(j, input_cn = c(Inf, 25))
  cls_req <- whep:::.ci_collapse_class_dt(j_req, "renormalised", "require_all")
  testthat::expect_equal(cls_req$input_cn, 25)

  df_pol <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = c(40.25, 40.25),
    polity_code = "ESP-1978-2025",
    year = 2015L,
    land_use = "cropland",
    c_input_mgc_ha_yr = c(NA_real_, 4.0),
    humified_fraction = c(NA_real_, 0.2),
    class_area_ha = c(0, 100),
    method_c_input = "m"
  )
  pol <- whep:::.ci_finalise(df_pol, "polity")
  testthat::expect_equal(pol$c_input_mgc_ha_yr, 4.0)
  testthat::expect_equal(pol$humified_fraction, 0.2)

  cg <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    cell_area_frac = 0
  )
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    item_prod_code = "15",
    crop_area_ha = Inf
  )
  ca <- whep:::.ci_crop_area(list(country_grid = cg, crop_patterns = cp))
  testthat::expect_equal(ca$crop_area_ha, 0)
})

testthat::test_that("missing required columns abort cleanly", {
  bad_crop <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    year = 2000L,
    humified_fraction = 0.2,
    crop_area_ha = 40
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.ci_cropland_class(bad_crop, NULL, basis = "renormalised"),
      "total_c_input_mgc_ha_yr",
      class = "rlang_error"
    )
  )

  x_ok <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = "grassland",
    c_input_mgc_ha_yr = 2.0,
    humified_fraction = 0.2,
    method_c_input = "g"
  )
  bad_lu <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = "grassland"
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.ci_attach_land_use_area(x_ok, bad_lu),
      "area_ha",
      class = "rlang_error"
    )
  )

  # Logical NA in method_residue_anchor coerces cleanly to character.
  c_log_na <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    year = 2000L,
    total_c_input_mgc_ha_yr = 3.0,
    humified_fraction = 0.2,
    crop_area_ha = 40,
    method_residue_anchor = NA
  )
  out_na <- whep:::.ci_cropland_class(
    c_log_na,
    NULL,
    basis = "renormalised",
    residue_anchor = "ensemble"
  )
  testthat::expect_identical(out_na$method_residue_anchor, "ensemble")
})
