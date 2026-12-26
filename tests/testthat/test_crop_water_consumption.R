# build_crop_water_consumption() keeps the per-CFT water per band (#916). Its contract
# is that summing it over bands gives back build_water_balance()'s per-CFT
# columns exactly, so most tests here compare the two on the same inputs.

# Synthetic inputs with realistic (non-unit) stand fractions and three bands
# carrying all three per-CFT cubes. Unit fractions would make weighted and
# unweighted sums agree and hide a weighting error.
.cwc_inputs <- function() {
  syn <- .wb_synthetic_monthly()
  cells <- dplyr::distinct(syn$inputs$prec, lon, lat, year)
  bands <- tibble::tribble(
    ~band, ~band_name,             ~blue, ~green, ~nir, ~frac,
    1L,    "rainfed maize",        0,     410,    0,    0.30,
    3L,    "irrigated maize",      220,   180,    190,  0.07,
    14L,   "rainfed grassland",    0,     520,    0,    0.45
  )
  grid <- tidyr::expand_grid(cells, bands) |>
    dplyr::mutate(scale = 1 + (lon > 0) * 0.3)
  syn$inputs$cft_consump_water_b <- .cwc_cube(grid, "blue")
  syn$inputs$cft_consump_water_g <- .cwc_cube(grid, "green")
  syn$inputs$cft_nir <- .cwc_cube(grid, "nir")
  syn$inputs$stand_frac <- .cwc_cube(dplyr::mutate(grid, scale = 1), "frac")
  syn$inputs
}

# One per-CFT cube from the band grid: column `col`, scaled per cell.
.cwc_cube <- function(grid, col) {
  dplyr::transmute(
    grid,
    lon,
    lat,
    year,
    band,
    band_name,
    value = .data[[col]] * scale
  )
}

.cwc_band_sums <- function(per_band) {
  per_band |>
    dplyr::summarise(
      dplyr::across(
        c(blue_consump_mm, green_consump_mm, cft_nir_mm),
        sum
      ),
      .by = c(lon, lat, year)
    ) |>
    dplyr::arrange(lon, lat, year)
}

testthat::test_that("summed over bands it equals build_water_balance()", {
  inputs <- .cwc_inputs()
  wb <- whep::build_water_balance(data = inputs) |>
    dplyr::arrange(lon, lat, year)
  per_band <- whep::build_crop_water_consumption(data = inputs)

  testthat::expect_equal(nrow(per_band), 6L)
  sums <- .cwc_band_sums(per_band)
  testthat::expect_identical(sums$blue_consump_mm, wb$blue_consump_mm)
  testthat::expect_identical(sums$green_consump_mm, wb$green_consump_mm)
  testthat::expect_identical(sums$cft_nir_mm, wb$cft_nir_mm)
  # The identity is not vacuous: every term carries water.
  testthat::expect_true(all(wb$blue_consump_mm > 0))
  testthat::expect_true(all(wb$cft_nir_mm > 0))
})

testthat::test_that("each band is its stand density times its fraction", {
  inputs <- .cwc_inputs()
  per_band <- whep::build_crop_water_consumption(data = inputs)
  maize <- dplyr::filter(
    per_band,
    band_name == "irrigated maize",
    lon < 0
  )
  testthat::expect_equal(maize$stand_frac, 0.07)
  testthat::expect_equal(maize$blue_consump_mm, 220 * 0.07)
  testthat::expect_equal(maize$cft_nir_mm, 190 * 0.07)
})

testthat::test_that("bands matches build_water_balance(bands = )", {
  inputs <- .cwc_inputs()
  pick <- c("rainfed grassland", "irrigated maize")
  wb <- whep::build_water_balance(data = inputs, bands = pick) |>
    dplyr::arrange(lon, lat, year)
  per_band <- whep::build_crop_water_consumption(data = inputs, bands = pick)

  testthat::expect_setequal(unique(per_band$band_name), pick)
  sums <- .cwc_band_sums(per_band)
  testthat::expect_identical(sums$blue_consump_mm, wb$blue_consump_mm)
  testthat::expect_identical(sums$green_consump_mm, wb$green_consump_mm)
})

testthat::test_that("an unknown band aborts rather than returning nothing", {
  testthat::expect_error(
    whep::build_crop_water_consumption(
      data = .cwc_inputs(),
      bands = "rainfed kale"
    ),
    "not in this input"
  )
})

testthat::test_that("polity volumes reconcile with the polity mean depths", {
  inputs <- .cwc_inputs()
  wb <- whep::build_water_balance(data = inputs, resolution = "polity") |>
    dplyr::arrange(area_code)
  vol <- whep::build_crop_water_consumption(
    data = inputs,
    resolution = "polity"
  )

  weight <- inputs$cell_polity |>
    dplyr::summarise(
      weight_ha = sum(polity_frac * cell_area_ha),
      .by = area_code
    )
  depth <- vol |>
    dplyr::summarise(
      dplyr::across(dplyr::ends_with("_m3"), sum),
      .by = area_code
    ) |>
    dplyr::left_join(weight, by = "area_code") |>
    dplyr::arrange(area_code)
  # 1 mm over 1 ha is 10 m3.
  testthat::expect_equal(
    depth$blue_consump_m3 / (10 * depth$weight_ha),
    wb$blue_consump_mm
  )
  testthat::expect_equal(
    depth$green_consump_m3 / (10 * depth$weight_ha),
    wb$green_consump_mm
  )
  testthat::expect_equal(
    depth$cft_nir_m3 / (10 * depth$weight_ha),
    wb$cft_nir_mm
  )
  testthat::expect_true(
    all(c("reporting_polity_code", "stand_area_ha") %in% names(vol))
  )
})

testthat::test_that("polity resolution needs the crosswalk", {
  inputs <- .cwc_inputs()
  inputs$cell_polity <- NULL
  testthat::expect_error(
    whep::build_crop_water_consumption(data = inputs, resolution = "polity"),
    "cell_polity"
  )
})

testthat::test_that("an absent cube stays NA, never zero", {
  inputs <- .cwc_inputs()
  testthat::local_mocked_bindings(
    read_lpjml_hydrology = function(var, ...) NULL,
    .package = "whep"
  )
  inputs$cft_nir <- NULL
  grid <- whep::build_crop_water_consumption(data = inputs)
  testthat::expect_true(all(is.na(grid$cft_nir_mm)))
  testthat::expect_false(anyNA(grid$green_consump_mm))

  poly <- whep::build_crop_water_consumption(
    data = inputs,
    resolution = "polity"
  )
  testthat::expect_true(all(is.na(poly$cft_nir_m3)))
})

testthat::test_that("unsimulated cells are dropped, partial NA is kept", {
  inputs <- .cwc_inputs()
  ocean <- inputs$cft_consump_water_b |>
    dplyr::filter(lon == min(lon)) |>
    dplyr::mutate(lon = 170.25, value = NA_real_)
  cubes <- c("cft_consump_water_b", "cft_consump_water_g", "cft_nir")
  inputs[c(cubes, "stand_frac")] <- purrr::map(
    inputs[c(cubes, "stand_frac")],
    \(x) dplyr::bind_rows(x, ocean)
  )
  # One band NA in a single cube only: that row must survive, showing NA.
  inputs$cft_nir <- dplyr::mutate(
    inputs$cft_nir,
    value = dplyr::if_else(band == 1L & lon < 0, NA_real_, value)
  )
  grid <- testthat::expect_no_warning(
    whep::build_crop_water_consumption(data = inputs)
  )
  testthat::expect_false(170.25 %in% grid$lon)
  testthat::expect_equal(nrow(grid), 6L)
  testthat::expect_equal(sum(is.na(grid$cft_nir_mm)), 1L)
})

testthat::test_that("absent cubes are read for the requested years only", {
  inputs <- .cwc_inputs()
  seen <- list()
  testthat::local_mocked_bindings(
    read_lpjml_hydrology = function(var, years = NULL, ...) {
      seen[[var]] <<- years
      inputs[[var]]
    },
    .package = "whep"
  )
  supplied <- inputs[c("stand_frac", "cell_polity")]
  out <- whep::build_crop_water_consumption(years = 2000L, data = supplied)
  testthat::expect_setequal(
    names(seen),
    c("cft_consump_water_b", "cft_consump_water_g", "cft_nir")
  )
  testthat::expect_true(all(purrr::map_lgl(seen, \(y) identical(y, 2000L))))
  testthat::expect_equal(nrow(out), 6L)
})

testthat::test_that("no cube at all aborts", {
  testthat::local_mocked_bindings(
    read_lpjml_hydrology = function(var, ...) NULL,
    .package = "whep"
  )
  testthat::expect_error(
    whep::build_crop_water_consumption(data = list()),
    "No per-CFT water cube"
  )
})

testthat::test_that("missing stand fractions abort, never an unweighted sum", {
  inputs <- .cwc_inputs()
  testthat::local_mocked_bindings(
    read_lpjml_hydrology = function(var, ...) NULL,
    .package = "whep"
  )
  inputs$stand_frac <- NULL
  testthat::expect_error(
    whep::build_crop_water_consumption(data = inputs),
    "per-STAND"
  )
})

testthat::test_that("blue water on a rainfed band warns (LPJmL 6.x defect)", {
  inputs <- .cwc_inputs()
  inputs$cft_consump_water_b <- dplyr::mutate(
    inputs$cft_consump_water_b,
    value = dplyr::if_else(band_name == "rainfed grassland", 400, value)
  )
  testthat::expect_warning(
    whep::build_crop_water_consumption(data = inputs),
    class = "whep_rainfed_blue_water"
  )
})

testthat::test_that("bands carry the build_crop_water_use() crop group", {
  grid <- whep::build_crop_water_consumption(data = .cwc_inputs())
  groups <- dplyr::distinct(grid, band_name, crop_group) |>
    dplyr::arrange(band_name)
  testthat::expect_identical(
    groups$crop_group,
    c(
      "cropland_irrigated_herbaceous",
      NA,
      "cropland_rainfed_herbaceous"
    )
  )
})

testthat::test_that("the example runs the real pipeline", {
  grid <- whep::build_crop_water_consumption(example = TRUE)
  poly <- whep::build_crop_water_consumption(
    resolution = "polity",
    example = TRUE
  )
  testthat::expect_equal(nrow(grid), 6L)
  testthat::expect_equal(nrow(poly), 6L)
  testthat::expect_false(anyNA(grid$blue_consump_mm))
  # 180 mm/yr per stand on a 5% stand is 9 mm/yr over the cell.
  testthat::expect_equal(
    grid$blue_consump_mm[grid$band == 17L & grid$lon > 0],
    9
  )
})

testthat::test_that("build_crop_water_consumption runs natively on polity_code without area_code", {
  inputs_area <- .cwc_inputs()
  area_pol <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = inputs_area
  )

  code_map <- c("11" = "AUT-1919-2025", "203" = "ESP-1978-2025")
  inputs_pol <- inputs_area
  inputs_pol$cell_polity <- inputs_pol$cell_polity |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
  testthat::expect_false("area_code" %in% names(inputs_pol$cell_polity))

  pol_agg <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = inputs_pol
  )
  testthat::expect_true("polity_code" %in% names(pol_agg))
  testthat::expect_false("area_code" %in% names(pol_agg))

  area_cmp <- area_pol |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::arrange(.data$year, .data$polity_code, .data$band)
  pol_cmp <- dplyr::arrange(pol_agg, .data$year, .data$polity_code, .data$band)
  testthat::expect_equal(
    pol_cmp[c(
      "stand_area_ha",
      "blue_consump_m3",
      "green_consump_m3",
      "cft_nir_m3"
    )],
    area_cmp[c(
      "stand_area_ha",
      "blue_consump_m3",
      "green_consump_m3",
      "cft_nir_m3"
    )],
    tolerance = 1e-12
  )
})

# ---- whep#1034: vacuous or unmatched cell_polity crosswalk ------------------

testthat::test_that("shifted or vacuous cell_polity cannot zero-fill polity water volumes", {
  inputs <- .cwc_inputs()

  shifted <- inputs
  shifted$cell_polity <- dplyr::mutate(inputs$cell_polity, lon = .data$lon + 5)
  unguarded_shift <- testthat::with_mocked_bindings(
    whep::build_crop_water_consumption(resolution = "polity", data = shifted),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  expect_supplied_guard(
    identity = nrow(unguarded_shift) == 0L &&
      sum(unguarded_shift$blue_consump_m3) == 0,
    guard = whep::build_crop_water_consumption(
      resolution = "polity",
      data = shifted
    )
  )

  # All-NA polity_frac produces NA volumes (never silent 0 m3) even when the
  # supplied guard is bypassed, and the guard still aborts.
  na_frac <- inputs
  na_frac$cell_polity <- dplyr::mutate(
    inputs$cell_polity,
    polity_frac = NA_real_
  )
  unguarded_na <- testthat::with_mocked_bindings(
    whep::build_crop_water_consumption(resolution = "polity", data = na_frac),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  expect_supplied_guard(
    identity = nrow(unguarded_na) > 0L &&
      all(is.na(unguarded_na$blue_consump_m3)) &&
      all(is.na(unguarded_na$green_consump_m3)),
    guard = whep::build_crop_water_consumption(
      resolution = "polity",
      data = na_frac
    )
  )

  zero_area <- inputs
  zero_area$cell_polity <- dplyr::mutate(
    inputs$cell_polity,
    cell_area_ha = 0
  )
  testthat::expect_error(
    whep::build_crop_water_consumption(resolution = "polity", data = zero_area),
    class = "whep_absent_input"
  )

  # Partial coverage (one cell unmatched) remains valid.
  partial <- inputs
  partial$cell_polity <- inputs$cell_polity[1, , drop = FALSE]
  out_partial <- testthat::expect_no_error(
    whep::build_crop_water_consumption(resolution = "polity", data = partial)
  )
  testthat::expect_true(all(out_partial$green_consump_m3 > 0))
})

testthat::test_that("unaligned/shuffled cubes, band-index-only inputs, and all-NA cubes preserve parity", {
  inputs <- .cwc_inputs()
  aligned_grid <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = inputs
  ) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$band)
  aligned_pol <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = inputs
  ) |>
    dplyr::arrange(.data$year, .data$area_code, .data$band)

  shuffled <- inputs
  shuffled$cft_consump_water_g <- inputs$cft_consump_water_g[
    rev(seq_len(nrow(inputs$cft_consump_water_g))),
  ]
  shuffled$stand_frac <- inputs$stand_frac[
    rev(seq_len(nrow(inputs$stand_frac))),
  ]
  shuf_grid <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = shuffled
  ) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$band)
  shuf_pol <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = shuffled
  ) |>
    dplyr::arrange(.data$year, .data$area_code, .data$band)

  testthat::expect_identical(shuf_grid, aligned_grid)
  testthat::expect_equal(shuf_pol, aligned_pol, tolerance = 1e-12)

  # Band-index-only cubes (no band_name column) key cleanly on `band`.
  no_bn <- inputs
  for (nm in c(
    "cft_consump_water_b",
    "cft_consump_water_g",
    "cft_nir",
    "stand_frac"
  )) {
    no_bn[[nm]] <- dplyr::select(no_bn[[nm]], -"band_name")
  }
  idx_grid <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = no_bn
  ) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$band)
  testthat::expect_true(all(is.na(idx_grid$band_name)))
  testthat::expect_true(all(is.na(idx_grid$crop_group)))
  testthat::expect_identical(
    idx_grid$green_consump_mm,
    aligned_grid$green_consump_mm
  )

  # All-NA cubes yield empty zero-row grid and polity tables cleanly.
  all_na <- inputs
  for (nm in c("cft_consump_water_b", "cft_consump_water_g", "cft_nir")) {
    all_na[[nm]]$value <- NA_real_
  }
  empty_g <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = all_na
  )
  empty_p <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = all_na
  )
  testthat::expect_identical(nrow(empty_g), 0L)
  testthat::expect_identical(nrow(empty_p), 0L)
})

testthat::test_that("scaling, zero-input, partition, and split-cell conservation hold", {
  inputs <- .cwc_inputs()
  base_grid <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = inputs
  ) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$band)
  base_pol <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = inputs
  ) |>
    dplyr::arrange(.data$year, .data$area_code, .data$band)

  # Idempotency across repeated calls.
  testthat::expect_identical(
    whep::build_crop_water_consumption(resolution = "grid", data = inputs) |>
      dplyr::arrange(.data$lon, .data$lat, .data$year, .data$band),
    base_grid
  )
  testthat::expect_identical(
    whep::build_crop_water_consumption(resolution = "polity", data = inputs) |>
      dplyr::arrange(.data$year, .data$area_code, .data$band),
    base_pol
  )

  # Linear scaling of per-stand depths scales depths and volumes by k, leaving
  # stand fractions and stand areas invariant.
  k <- 2.5
  scaled_w <- inputs
  for (nm in c("cft_consump_water_b", "cft_consump_water_g", "cft_nir")) {
    scaled_w[[nm]] <- dplyr::mutate(inputs[[nm]], value = .data$value * k)
  }
  grid_k <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = scaled_w
  ) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$band)
  pol_k <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = scaled_w
  ) |>
    dplyr::arrange(.data$year, .data$area_code, .data$band)
  testthat::expect_identical(grid_k$stand_frac, base_grid$stand_frac)
  testthat::expect_equal(
    grid_k$blue_consump_mm,
    base_grid$blue_consump_mm * k,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    grid_k$green_consump_mm,
    base_grid$green_consump_mm * k,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    grid_k$cft_nir_mm,
    base_grid$cft_nir_mm * k,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    pol_k$stand_area_ha,
    base_pol$stand_area_ha,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    pol_k$blue_consump_m3,
    base_pol$blue_consump_m3 * k,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    pol_k$green_consump_m3,
    base_pol$green_consump_m3 * k,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    pol_k$cft_nir_m3,
    base_pol$cft_nir_m3 * k,
    tolerance = 1e-12
  )

  # Scaling stand_frac by c scales depths, stand_area_ha, and volumes by c.
  c_fac <- 0.5
  scaled_sf <- inputs
  scaled_sf$stand_frac <- dplyr::mutate(
    inputs$stand_frac,
    value = .data$value * c_fac
  )
  pol_sf <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = scaled_sf
  ) |>
    dplyr::arrange(.data$year, .data$area_code, .data$band)
  testthat::expect_equal(
    pol_sf$stand_area_ha,
    base_pol$stand_area_ha * c_fac,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    pol_sf$blue_consump_m3 + pol_sf$green_consump_m3,
    (base_pol$blue_consump_m3 + base_pol$green_consump_m3) * c_fac,
    tolerance = 1e-12
  )

  # Zero water depths yield exact zero depths and volumes with positive area.
  zero_w <- inputs
  for (nm in c("cft_consump_water_b", "cft_consump_water_g", "cft_nir")) {
    zero_w[[nm]] <- dplyr::mutate(inputs[[nm]], value = 0)
  }
  grid_0 <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = zero_w
  )
  pol_0 <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = zero_w
  )
  testthat::expect_true(all(grid_0$blue_consump_mm == 0))
  testthat::expect_true(all(grid_0$green_consump_mm == 0))
  testthat::expect_true(all(grid_0$cft_nir_mm == 0))
  testthat::expect_true(all(pol_0$blue_consump_m3 == 0))
  testthat::expect_true(all(pol_0$green_consump_m3 == 0))
  testthat::expect_true(all(pol_0$stand_area_ha > 0))

  # Rainfed + irrigated band partition conserves total blue + green water.
  rf_bands <- c("rainfed maize", "rainfed grassland")
  ir_bands <- "irrigated maize"
  pol_rf <- whep::build_crop_water_consumption(
    resolution = "polity",
    bands = rf_bands,
    data = inputs
  )
  pol_ir <- whep::build_crop_water_consumption(
    resolution = "polity",
    bands = ir_bands,
    data = inputs
  )
  tot_full <- sum(base_pol$blue_consump_m3 + base_pol$green_consump_m3)
  tot_part <- sum(pol_rf$blue_consump_m3 + pol_rf$green_consump_m3) +
    sum(pol_ir$blue_consump_m3 + pol_ir$green_consump_m3)
  testthat::expect_equal(tot_part, tot_full, tolerance = 1e-12)
  testthat::expect_equal(sum(pol_rf$blue_consump_m3), 0)
  testthat::expect_gt(sum(pol_ir$blue_consump_m3), 0)

  # Splitting one cell across two polities (0.4 + 0.6 = 1.0) conserves global
  # stand area and per-band blue, green, and NIR water volumes.
  split_inp <- inputs
  cp_a <- dplyr::mutate(inputs$cell_polity[1L, ], polity_frac = 0.4)
  cp_b <- dplyr::mutate(
    inputs$cell_polity[1L, ],
    area_code = 203L,
    polity_frac = 0.6
  )
  split_inp$cell_polity <- dplyr::bind_rows(
    cp_a,
    cp_b,
    inputs$cell_polity[2L, ]
  )
  pol_split <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = split_inp
  )
  sum_base <- base_pol |>
    dplyr::summarise(
      dplyr::across(
        c(
          "stand_area_ha",
          "blue_consump_m3",
          "green_consump_m3",
          "cft_nir_m3"
        ),
        sum
      ),
      .by = "band"
    ) |>
    dplyr::arrange(.data$band)
  sum_split <- pol_split |>
    dplyr::summarise(
      dplyr::across(
        c(
          "stand_area_ha",
          "blue_consump_m3",
          "green_consump_m3",
          "cft_nir_m3"
        ),
        sum
      ),
      .by = "band"
    ) |>
    dplyr::arrange(.data$band)
  testthat::expect_equal(sum_split, sum_base, tolerance = 1e-12)
})

testthat::test_that("edge cases: 0-row, single-row, multi-year, warnings, aborts, and dt", {
  inputs <- .cwc_inputs()

  # Invalid resolution aborts via arg_match.
  testthat::expect_error(
    whep::build_crop_water_consumption(
      resolution = "basin",
      data = inputs
    )
  )

  # Filtering by band name without band_name column aborts cleanly.
  no_bn <- inputs
  for (nm in c(
    "cft_consump_water_b",
    "cft_consump_water_g",
    "cft_nir",
    "stand_frac"
  )) {
    no_bn[[nm]] <- dplyr::select(no_bn[[nm]], -"band_name")
  }
  testthat::expect_error(
    whep::build_crop_water_consumption(bands = "rainfed maize", data = no_bn),
    "band_name"
  )

  # Missing both band and band_name aborts cleanly.
  no_key <- no_bn
  for (nm in c(
    "cft_consump_water_b",
    "cft_consump_water_g",
    "cft_nir",
    "stand_frac"
  )) {
    no_key[[nm]] <- dplyr::select(no_key[[nm]], -"band")
  }
  testthat::expect_error(
    whep::build_crop_water_consumption(data = no_key),
    "band"
  )

  # True 0-row inputs succeed across grid, legacy polity, and native polity.
  zero_rows <- inputs
  for (nm in c(
    "cft_consump_water_b",
    "cft_consump_water_g",
    "cft_nir",
    "stand_frac"
  )) {
    zero_rows[[nm]] <- inputs[[nm]][0L, ]
  }
  g0 <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = zero_rows
  )
  p0 <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = zero_rows
  )
  zero_nat <- zero_rows
  zero_nat$cell_polity <- zero_rows$cell_polity |>
    dplyr::mutate(polity_code = c("AUT-1919-2025", "BRA-1889-2025")) |>
    dplyr::select(-"area_code")
  p0_nat <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = zero_nat
  )
  testthat::expect_identical(nrow(g0), 0L)
  testthat::expect_identical(nrow(p0), 0L)
  testthat::expect_identical(nrow(p0_nat), 0L)
  testthat::expect_true("polity_code" %in% names(p0_nat))
  testthat::expect_false("area_code" %in% names(p0_nat))

  # Empty bands filter returns a 0-row grid with documented columns.
  empty_b <- whep::build_crop_water_consumption(
    bands = character(0),
    data = inputs
  )
  testthat::expect_identical(nrow(empty_b), 0L)
  testthat::expect_true(all(
    c("blue_consump_mm", "green_consump_mm", "cft_nir_mm", "crop_group") %in%
      names(empty_b)
  ))

  # Single-row, single-cell, single-band input works at grid and polity level.
  one <- inputs
  for (nm in c(
    "cft_consump_water_b",
    "cft_consump_water_g",
    "cft_nir",
    "stand_frac"
  )) {
    one[[nm]] <- inputs[[nm]][2L, ]
  }
  one$cell_polity <- inputs$cell_polity[1L, ]
  g1 <- whep::build_crop_water_consumption(resolution = "grid", data = one)
  p1 <- whep::build_crop_water_consumption(resolution = "polity", data = one)
  testthat::expect_identical(nrow(g1), 1L)
  testthat::expect_identical(nrow(p1), 1L)
  testthat::expect_equal(
    p1$blue_consump_m3,
    g1$blue_consump_mm *
      one$cell_polity$polity_frac *
      one$cell_polity$cell_area_ha *
      10,
    tolerance = 1e-12
  )

  # Multi-year cubes keep distinct annual results without cross-year mixing.
  two_yr <- inputs
  for (nm in c(
    "cft_consump_water_b",
    "cft_consump_water_g",
    "cft_nir",
    "stand_frac"
  )) {
    mult <- if (nm == "stand_frac") 1 else 2
    yr2 <- dplyr::mutate(
      inputs[[nm]],
      year = 2001L,
      value = .data$value * mult
    )
    two_yr[[nm]] <- dplyr::bind_rows(inputs[[nm]], yr2)
  }
  pol_2yr <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = two_yr
  )
  y2000 <- dplyr::filter(pol_2yr, .data$year == 2000L) |>
    dplyr::arrange(.data$area_code, .data$band)
  y2001 <- dplyr::filter(pol_2yr, .data$year == 2001L) |>
    dplyr::arrange(.data$area_code, .data$band)
  testthat::expect_equal(
    y2001$green_consump_m3,
    y2000$green_consump_m3 * 2,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    y2001$stand_area_ha,
    y2000$stand_area_ha,
    tolerance = 1e-12
  )

  # Rainfed blue tolerance boundary: <= 10% does not warn; > 10% warns.
  at_tol <- inputs
  at_tol$cft_consump_water_b <- dplyr::mutate(
    inputs$cft_consump_water_b,
    value = dplyr::if_else(
      .data$band_name == "rainfed maize",
      40,
      .data$value
    )
  )
  testthat::expect_no_warning(
    whep::build_crop_water_consumption(data = at_tol)
  )

  # All-zero stand_frac on positive water aborts; partial NA stand_frac warns.
  sf_zero <- inputs
  sf_zero$stand_frac$value <- 0
  testthat::expect_error(
    whep::build_crop_water_consumption(data = sf_zero),
    class = "whep_absent_input"
  )
  sf_part_na <- inputs
  sf_part_na$stand_frac$value[1L] <- NA_real_
  testthat::expect_warning(
    out_pna <- whep::build_crop_water_consumption(data = sf_part_na),
    "match no stand fraction"
  )
  testthat::expect_equal(out_pna$stand_frac[1L], 0)
  testthat::expect_equal(out_pna$green_consump_mm[1L], 0)

  # Single supplied cube (green only) leaves blue and NIR strictly NA.
  testthat::local_mocked_bindings(
    read_lpjml_hydrology = function(var, ...) NULL,
    .package = "whep"
  )
  green_only <- inputs[c("cft_consump_water_g", "stand_frac", "cell_polity")]
  g_only <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = green_only
  )
  p_only <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = green_only
  )
  testthat::expect_true(all(is.na(g_only$blue_consump_mm)))
  testthat::expect_true(all(is.na(g_only$cft_nir_mm)))
  testthat::expect_false(anyNA(g_only$green_consump_mm))
  testthat::expect_true(all(is.na(p_only$blue_consump_m3)))
  testthat::expect_true(all(is.na(p_only$cft_nir_m3)))
  testthat::expect_true(all(p_only$green_consump_m3 > 0))

  # Unmapped area_code keeps NA reporting_polity_code instead of dropping rows.
  unmap <- inputs
  unmap$cell_polity$area_code[1L] <- 99999L
  p_unmap <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = unmap
  )
  testthat::expect_identical(nrow(p_unmap), 6L)
  testthat::expect_true(
    all(is.na(p_unmap$reporting_polity_code[p_unmap$area_code == 99999L]))
  )

  # Mixed band columns (one cube drops band) and double years keep exact parity.
  mixed <- inputs
  mixed$cft_consump_water_b <- dplyr::select(
    inputs$cft_consump_water_b,
    -"band"
  )
  mixed$cft_consump_water_g <- dplyr::mutate(
    inputs$cft_consump_water_g[
      rev(seq_len(nrow(inputs$cft_consump_water_g))),
    ],
    year = as.double(.data$year)
  )
  g_mix <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = mixed
  ) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$band_name)
  g_ref <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = inputs
  ) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$band_name)
  testthat::expect_equal(
    g_mix[c("blue_consump_mm", "green_consump_mm", "cft_nir_mm")],
    g_ref[c("blue_consump_mm", "green_consump_mm", "cft_nir_mm")],
    tolerance = 1e-12
  )

  # data.table inputs with bands filter stay unmutated and return plain tibble.
  dt_in <- inputs
  dt_names <- c(
    "cft_consump_water_b",
    "cft_consump_water_g",
    "cft_nir",
    "stand_frac",
    "cell_polity"
  )
  snaps <- list()
  for (nm in dt_names) {
    dt_in[[nm]] <- data.table::as.data.table(inputs[[nm]])
    snaps[[nm]] <- data.table::copy(dt_in[[nm]])
  }
  out_dt <- whep::build_crop_water_consumption(
    resolution = "polity",
    bands = c("rainfed maize", "irrigated maize"),
    data = dt_in
  )
  for (nm in dt_names) {
    testthat::expect_identical(dt_in[[nm]], snaps[[nm]])
  }
  testthat::expect_s3_class(out_dt, "tbl_df")
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  ref_sub <- whep::build_crop_water_consumption(
    resolution = "polity",
    bands = c("rainfed maize", "irrigated maize"),
    data = inputs
  )
  testthat::expect_equal(
    dplyr::arrange(out_dt, .data$year, .data$area_code, .data$band),
    dplyr::arrange(ref_sub, .data$year, .data$area_code, .data$band),
    tolerance = 1e-12
  )
})

testthat::test_that("restricted provenance propagates on crop water paths", {
  inp <- whep:::.example_cft_water_inputs()

  # Aligned grid path from restricted blue cube.
  res_b <- inp
  res_b$cft_consump_water_b <- whep::whep_carry_access(
    dplyr::mutate(inp$cft_consump_water_b, data_access = "restricted")
  )
  g_al <- whep::build_crop_water_consumption(resolution = "grid", data = res_b)
  testthat::expect_identical(whep::whep_data_access(g_al), "restricted")
  testthat::expect_s3_class(g_al, "whep_restricted_tbl")
  testthat::expect_null(attr(g_al, ".internal.selfref"))

  # Unaligned/joined grid path from restricted green cube (class-only mark).
  res_g <- inp
  res_g$cft_consump_water_g <- whep::whep_carry_access(
    dplyr::mutate(inp$cft_consump_water_g, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  res_g$cft_consump_water_g <- res_g$cft_consump_water_g[
    rev(seq_len(nrow(res_g$cft_consump_water_g))),
  ]
  g_jn <- whep::build_crop_water_consumption(resolution = "grid", data = res_g)
  testthat::expect_identical(whep::whep_data_access(g_jn), "restricted")
  testthat::expect_s3_class(g_jn, "whep_restricted_tbl")
  testthat::expect_null(attr(g_jn, ".internal.selfref"))

  # Native and legacy polity paths from restricted stand_frac.
  res_sf <- inp
  res_sf$stand_frac <- whep::whep_carry_access(
    dplyr::mutate(inp$stand_frac, data_access = "restricted")
  )
  p_nat <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = res_sf
  )
  testthat::expect_identical(whep::whep_data_access(p_nat), "restricted")
  testthat::expect_s3_class(p_nat, "whep_restricted_tbl")

  res_leg <- .cwc_inputs()
  res_leg$stand_frac <- whep::whep_carry_access(
    dplyr::mutate(res_leg$stand_frac, data_access = "restricted")
  )
  p_leg <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = res_leg
  )
  testthat::expect_identical(whep::whep_data_access(p_leg), "restricted")
  testthat::expect_s3_class(p_leg, "whep_restricted_tbl")

  # Restricted cell_polity marks polity output (including 0-row) but not grid.
  res_cp <- inp
  res_cp$cell_polity <- whep::whep_carry_access(
    dplyr::mutate(inp$cell_polity, data_access = "restricted")
  )
  g_cp <- whep::build_crop_water_consumption(resolution = "grid", data = res_cp)
  p_cp <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = res_cp
  )
  testthat::expect_identical(whep::whep_data_access(g_cp), "unknown")
  testthat::expect_identical(whep::whep_data_access(p_cp), "restricted")
  testthat::expect_s3_class(p_cp, "whep_restricted_tbl")

  res_cp0 <- res_cp
  for (nm in c(
    "cft_consump_water_b",
    "cft_consump_water_g",
    "cft_nir",
    "stand_frac"
  )) {
    res_cp0[[nm]] <- res_cp[[nm]][0L, ]
  }
  p_cp0 <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = res_cp0
  )
  testthat::expect_identical(nrow(p_cp0), 0L)
  testthat::expect_identical(whep::whep_data_access(p_cp0), "restricted")
})

testthat::test_that("factor band_name works on grid and polity paths", {
  inp <- whep:::.example_cft_water_inputs()
  ref_g <- whep::build_crop_water_consumption(resolution = "grid", data = inp)
  ref_p <- whep::build_crop_water_consumption(resolution = "polity", data = inp)

  fac_all <- inp
  cube_nms <- c(
    "cft_consump_water_b",
    "cft_consump_water_g",
    "cft_nir",
    "stand_frac"
  )
  for (nm in cube_nms) {
    fac_all[[nm]]$band_name <- factor(fac_all[[nm]]$band_name)
  }
  out_g <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = fac_all
  )
  out_p <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = fac_all
  )
  testthat::expect_type(out_g$band_name, "character")
  testthat::expect_identical(out_g, ref_g)
  testthat::expect_identical(out_p, ref_p)

  # Mixed factor/character band_name on unaligned joined path.
  fac_mix <- inp
  fac_mix$cft_consump_water_b$band_name <- factor(
    fac_mix$cft_consump_water_b$band_name
  )
  fac_mix$cft_consump_water_g <- fac_mix$cft_consump_water_g[
    rev(seq_len(nrow(fac_mix$cft_consump_water_g))),
  ]
  out_mix <- whep::build_crop_water_consumption(
    resolution = "grid",
    data = fac_mix
  ) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$band)
  testthat::expect_identical(
    out_mix,
    dplyr::arrange(ref_g, .data$lon, .data$lat, .data$year, .data$band)
  )
})

testthat::test_that("partial NA cell_polity weights yield NA volumes", {
  inp <- whep:::.example_cft_water_inputs()
  inp$cell_polity$polity_frac[2L] <- NA_real_
  out <- whep::build_crop_water_consumption(resolution = "polity", data = inp)

  na_pol <- dplyr::filter(out, .data$polity_code == "ESP-1800-2025")
  ok_pol <- dplyr::filter(out, .data$polity_code != "ESP-1800-2025")
  testthat::expect_gt(nrow(na_pol), 0L)
  testthat::expect_true(all(is.na(na_pol$stand_area_ha)))
  testthat::expect_true(all(is.na(na_pol$blue_consump_m3)))
  testthat::expect_true(all(is.na(na_pol$green_consump_m3)))
  testthat::expect_true(all(is.na(na_pol$cft_nir_m3)))
  testthat::expect_true(all(ok_pol$green_consump_m3 > 0))

  # Multi-cell polity with one valid cell and one NA cell_area_ha yields NA.
  multi <- .cwc_inputs()
  multi$cell_polity$area_code <- c(203L, 203L)
  multi$cell_polity$cell_area_ha[2L] <- NA_real_
  out_m <- whep::build_crop_water_consumption(
    resolution = "polity",
    data = multi
  )
  testthat::expect_true(all(is.na(out_m$stand_area_ha)))
  testthat::expect_true(all(is.na(out_m$blue_consump_m3)))
  testthat::expect_true(all(is.na(out_m$green_consump_m3)))
  testthat::expect_true(all(is.na(out_m$cft_nir_m3)))
})

testthat::test_that("disjoint band keys across cubes abort cleanly", {
  inp <- whep:::.example_cft_water_inputs()
  inp$cft_consump_water_b <- dplyr::select(
    inp$cft_consump_water_b,
    -"band_name"
  )
  inp$cft_consump_water_g <- dplyr::select(inp$cft_consump_water_g, -"band")
  inp$cft_nir <- dplyr::select(inp$cft_nir, -"band")

  testthat::expect_error(
    whep::build_crop_water_consumption(data = inp),
    class = "whep_cwc_band_key"
  )
})
