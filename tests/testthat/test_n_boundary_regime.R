# Rainfed/irrigated comparison units of the critical-N boundary (issue
# #1345). Every expected value is derived by hand in the test that uses it.

.nbr_critical <- function(land_use = "ara", value = 50, area = 100) {
  tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    value = value,
    source_area_ha = area,
    image_region = 11L,
    critical_var = "critical_n_surplus",
    critical_land_use = land_use,
    critical_threshold = "mi",
    critical_year = 2010L
  )
}

# The worked cell of the issue: an allowance of 50 kg/ha on 100 ha = 5 t,
# shared 70/30 by area, so 3.5 t rainfed and 1.5 t irrigated. The rainfed
# part is 3 t under its share and the irrigated part 5 t over.
.nbr_surplus <- function() {
  tibble::tribble(
    ~area_code, ~item_cbs_code, ~water_regime, ~area_ha, ~surplus_n_t,
    1L,         2511L,          "rainfed",     50,       0.25,
    1L,         2511L,          "irrigated",   30,       6.5,
    2L,         2513L,          "rainfed",     20,       0.25,
    2L,         2513L,          "irrigated",   0,        0
  ) |>
    dplyr::mutate(
      lon = 0.25,
      lat = 0.25,
      year = 2010L,
      n_input_std_t = abs(.data$surplus_n_t) + 1
    )
}

.nbr_run <- function(
  regime_comparison,
  resolution = "cell",
  surplus = .nbr_surplus(),
  ...
) {
  whep::build_n_boundary_exceedance(
    surplus = surplus,
    critical = .nbr_critical(),
    land_use = "ara",
    resolution = resolution,
    actual_year = 2010L,
    critical_reference_year = 2010L,
    regime_comparison = regime_comparison,
    ...
  )
}

testthat::test_that("separate parts do not net irrigated excess away", {
  netted <- .nbr_run("netted")
  separate <- .nbr_run("separate")
  testthat::expect_equal(netted$cell_positive_overshoot_n_t, 2)
  testthat::expect_equal(separate$cell_positive_overshoot_n_t, 5)
  # Actual, allowance and signed margin are those of the netted cell.
  testthat::expect_equal(separate$cell_actual_n_t, 7)
  testthat::expect_equal(separate$cell_critical_n_t, 5)
  testthat::expect_equal(separate$cell_signed_margin_n_t, 2)
  testthat::expect_equal(separate$rainfed_actual_n_t, 0.5)
  testthat::expect_equal(separate$rainfed_critical_n_t, 3.5)
  testthat::expect_equal(separate$rainfed_positive_overshoot_n_t, 0)
  testthat::expect_equal(separate$irrigated_actual_n_t, 6.5)
  testthat::expect_equal(separate$irrigated_critical_n_t, 1.5)
  testthat::expect_equal(separate$irrigated_positive_overshoot_n_t, 5)
  testthat::expect_identical(separate$regime_comparison, "separate")
  testthat::expect_identical(netted$regime_comparison, "netted")
  testthat::expect_true(is.na(netted$irrigated_positive_overshoot_n_t))
})

testthat::test_that("crop rows share their own part's allowance", {
  grid <- .nbr_run("separate", "grid")
  crop <- dplyr::filter(
    grid,
    .data$attribution_record_type == "crop_allocation"
  )
  rainfed <- dplyr::filter(crop, .data$water_regime == "rainfed")
  # The rainfed part (0.5 t, allowance 3.5 t) is split equally between the
  # two crops; the irrigated part is crop 2511 alone (crop 2513 has no
  # irrigated pressure), so it takes the whole irrigated overshoot.
  testthat::expect_equal(rainfed$pressure_share, c(0.5, 0.5))
  testthat::expect_equal(rainfed$critical_n_t, c(1.75, 1.75))
  testthat::expect_equal(rainfed$exceedance_n_t, c(0, 0))
  irrigated <- dplyr::filter(
    crop,
    .data$water_regime == "irrigated",
    .data$item_cbs_code == 2511L
  )
  testthat::expect_equal(irrigated$critical_n_t, 1.5)
  testthat::expect_equal(irrigated$exceedance_n_t, 5)
  testthat::expect_equal(irrigated$regime_positive_overshoot_n_t, 5)
  # The zero-pressure irrigated row of 2513 takes a zero share of its part.
  testthat::expect_equal(sum(grid$exceedance_n_t), 5)
  testthat::expect_equal(
    sum(grid$critical_n_t) + sum(grid$unallocated_critical_n_t),
    5
  )
  country <- .nbr_run("separate", "country")
  testthat::expect_equal(
    country$exceedance_n_t[country$item_cbs_code == 2511L],
    5
  )
  testthat::expect_identical(unique(country$regime_comparison), "separate")
})

testthat::test_that("separate equals netted when no part nets against another", {
  # Pressure proportional to area: both parts sit at the same intensity, so
  # neither has headroom the other could have used.
  proportional <- .nbr_surplus() |>
    dplyr::mutate(surplus_n_t = .data$area_ha * 0.08)
  netted <- .nbr_run("netted", surplus = proportional)
  separate <- .nbr_run("separate", surplus = proportional)
  testthat::expect_equal(
    separate$cell_positive_overshoot_n_t,
    netted$cell_positive_overshoot_n_t
  )
  testthat::expect_equal(netted$cell_positive_overshoot_n_t, 3)
  # A balance built without the split carries every row as rainfed.
  rainfed_only <- .nbr_surplus() |>
    dplyr::mutate(water_regime = "rainfed") |>
    dplyr::summarise(
      area_ha = sum(.data$area_ha),
      surplus_n_t = sum(.data$surplus_n_t),
      n_input_std_t = sum(.data$n_input_std_t),
      .by = c(
        "lon",
        "lat",
        "area_code",
        "item_cbs_code",
        "year",
        "water_regime"
      )
    )
  testthat::expect_equal(
    .nbr_run("separate", surplus = rainfed_only)$cell_positive_overshoot_n_t,
    .nbr_run("netted")$cell_positive_overshoot_n_t
  )
})

testthat::test_that("netted output is unchanged by carrying the regime rows", {
  collapsed <- .nbr_surplus() |>
    dplyr::summarise(
      area_ha = sum(.data$area_ha),
      surplus_n_t = sum(.data$surplus_n_t),
      n_input_std_t = sum(.data$n_input_std_t),
      .by = c("lon", "lat", "area_code", "item_cbs_code", "year")
    )
  testthat::expect_equal(
    .nbr_run("netted", "grid"),
    .nbr_run("netted", "grid", surplus = collapsed)
  )
  testthat::expect_equal(
    .nbr_run("netted"),
    .nbr_run("netted", surplus = collapsed)
  )
})

testthat::test_that("the grassland-split components separate their parts", {
  # Cell B of the split fixture, 2015: managed = crop 2511 (100 ha, 15 t)
  # against 50 kg/ha on 100 ha = 5 t; extensive = grass 3000 (200 ha, 2 t)
  # against 30 kg/ha on 200 ha = 6 t. Split the crop 60/40 by area with the
  # irrigated part carrying 14 t: rainfed 1 t against 3 t, irrigated 14 t
  # against 2 t. Netted managed overshoot 10 t; separate 12 t.
  surplus <- .gs_surplus() |>
    dplyr::mutate(water_regime = "rainfed")
  b_crop <- surplus$lon == 0.75 & surplus$item_cbs_code == 2511L
  irrigated <- surplus[b_crop, ] |>
    dplyr::mutate(
      water_regime = "irrigated",
      area_ha = 40,
      surplus_n_t = 14,
      n_input_std_t = 14
    )
  surplus$area_ha[b_crop] <- 60
  surplus$surplus_n_t[b_crop] <- 1
  surplus$n_input_std_t[b_crop] <- 1
  surplus <- dplyr::bind_rows(surplus, irrigated)
  run <- \(mode, resolution) {
    suppressMessages(whep::build_n_boundary_exceedance(
      surplus = surplus,
      critical = .gs_critical(),
      land_use = "all",
      resolution = resolution,
      actual_year = 2015L,
      critical_reference_year = 2010L,
      grassland = .gs_grassland(),
      regime_comparison = mode
    ))
  }
  netted <- run("netted", "cell")
  separate <- run("separate", "cell")
  b <- .gs_cell_id("B")
  testthat::expect_equal(
    netted$managed_positive_overshoot_n_t[netted$cell_id == b],
    10
  )
  testthat::expect_equal(
    separate$managed_positive_overshoot_n_t[separate$cell_id == b],
    12
  )
  # Extensive headroom still never nets against managed excess, and the
  # managed allowance is unchanged.
  testthat::expect_equal(
    separate$cell_positive_overshoot_n_t[separate$cell_id == b],
    12
  )
  testthat::expect_equal(
    separate$managed_critical_n_t[separate$cell_id == b],
    5
  )
  # Every other cell has its pressure in one part only: nothing moves.
  others <- netted$cell_id != b
  testthat::expect_equal(
    separate$cell_positive_overshoot_n_t[others],
    netted$cell_positive_overshoot_n_t[others]
  )
  # The crop rows reconcile to their part, component and cell (asserted
  # inside), and the attributed exceedance is the cell exceedance.
  grid <- run("separate", "grid")
  testthat::expect_equal(
    sum(grid$exceedance_n_t) + sum(grid$unallocated_positive_overshoot_n_t),
    sum(separate$cell_positive_overshoot_n_t, na.rm = TRUE)
  )
})

testthat::test_that("separate refuses rows that carry no regime", {
  unsplit <- dplyr::select(.nbr_surplus(), -"water_regime")
  testthat::expect_error(
    .nbr_run("separate", surplus = unsplit),
    class = "whep_nbx_regime_missing"
  )
  # The netted comparison has nothing to refuse.
  testthat::expect_no_error(.nbr_run("netted", surplus = unsplit))
  odd <- .nbr_surplus()
  odd$water_regime[[2L]] <- NA_character_
  testthat::expect_error(
    .nbr_run("separate", surplus = odd),
    class = "whep_nbx_regime_bad"
  )
})

testthat::test_that("a part area that is missing aborts", {
  surplus <- .nbr_surplus()
  surplus$area_ha[[1L]] <- NA_real_
  testthat::expect_error(
    .nbr_run("separate", surplus = surplus),
    class = "whep_nbx_regime_area"
  )
})

testthat::test_that("a unit without area gives its allowance to its one part", {
  no_area <- .nbr_surplus() |>
    dplyr::mutate(
      area_ha = 0,
      surplus_n_t = dplyr::if_else(
        .data$water_regime == "rainfed",
        .data$surplus_n_t,
        0
      )
    )
  # Only the rainfed part carries pressure (0.5 t): it takes the whole 5 t
  # allowance, which is the netted comparison.
  separate <- .nbr_run("separate", surplus = no_area)
  testthat::expect_equal(separate$rainfed_critical_n_t, 5)
  testthat::expect_equal(separate$irrigated_critical_n_t, 0)
  testthat::expect_equal(
    separate$cell_positive_overshoot_n_t,
    .nbr_run("netted", surplus = no_area)$cell_positive_overshoot_n_t
  )
  both <- dplyr::mutate(.nbr_surplus(), area_ha = 0)
  testthat::expect_error(
    .nbr_run("separate", surplus = both),
    class = "whep_nbx_regime_no_area"
  )
})

testthat::test_that("a negative allowance is shared by area as it stands", {
  # keep: -20 kg/ha on 100 ha = -2 t, shared -1.4 t rainfed and -0.6 t
  # irrigated; overshoots 0.5 + 1.4 = 1.9 and 6.5 + 0.6 = 7.1.
  run <- \(negative_critical) {
    whep::build_n_boundary_exceedance(
      surplus = .nbr_surplus(),
      critical = .nbr_critical(value = -20),
      land_use = "ara",
      resolution = "cell",
      actual_year = 2010L,
      critical_reference_year = 2010L,
      negative_critical = negative_critical,
      regime_comparison = "separate"
    )
  }
  keep <- run("keep")
  testthat::expect_equal(keep$rainfed_positive_overshoot_n_t, 1.9)
  testthat::expect_equal(keep$irrigated_positive_overshoot_n_t, 7.1)
  testthat::expect_equal(keep$cell_positive_overshoot_n_t, 9)
  # clamp: a zero allowance, so each part overshoots by its own surplus.
  testthat::expect_equal(run("clamp")$cell_positive_overshoot_n_t, 7)
})

testthat::test_that("the country table compares the parts it was given", {
  surplus <- .nbr_surplus()
  ag_land <- tibble::tibble(
    area_code = c(1L, 2L),
    year = 2010L,
    area_ha = c(80, 20)
  )
  separate <- whep::build_n_boundary_country(
    .nbr_run("separate", "grid"),
    surplus,
    ag_land
  )
  netted <- whep::build_n_boundary_country(
    .nbr_run("netted", "grid"),
    surplus,
    ag_land
  )
  testthat::expect_equal(sum(separate$country$exceedance_n_t), 5)
  testthat::expect_equal(sum(netted$country$exceedance_n_t), 2)
  # Inputs are joined regime by regime, so none is counted twice.
  testthat::expect_equal(
    sum(separate$country$input_std_n_t),
    sum(surplus$n_input_std_t)
  )
  testthat::expect_equal(
    separate$country$input_std_n_t,
    netted$country$input_std_n_t
  )
  # Country 1's irrigated row lies in an exceeding part, its rainfed row in
  # a part within its allowance; netted, both lie in one exceeding cell.
  c1 <- dplyr::filter(separate$country, .data$area_code == 1L)
  testthat::expect_equal(c1$positive_surplus_n_t, 6.75)
  testthat::expect_equal(c1$exceeding_surplus_n_t, 6.5)
  c1_netted <- dplyr::filter(netted$country, .data$area_code == 1L)
  testthat::expect_equal(c1_netted$exceeding_surplus_n_t, 6.75)
  testthat::expect_equal(separate$diagnostics$exceedance_gap_n_t, 0)
})

testthat::test_that("separate regime comparison runs on pure polity_code with parity", {
  code_map <- c("1" = "ARM-1991-2025", "2" = "AFG-1919-2025")
  surplus_pol <- .nbr_surplus() |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
  testthat::expect_false("area_code" %in% names(surplus_pol))

  grid_area <- .nbr_run("separate", "grid")
  grid_pol <- .nbr_run("separate", "grid", surplus = surplus_pol)
  testthat::expect_true("polity_code" %in% names(grid_pol))
  testthat::expect_false("area_code" %in% names(grid_pol))
  testthat::expect_equal(grid_pol$exceedance_n_t, grid_area$exceedance_n_t)
  testthat::expect_equal(grid_pol$critical_n_t, grid_area$critical_n_t)

  # Grassland-split + separate exercises .nbx_regime_rows() directly.
  gs_area <- .gs_surplus() |>
    dplyr::mutate(water_regime = "rainfed")
  b_crop <- gs_area$lon == 0.75 & gs_area$item_cbs_code == 2511L
  irrigated <- gs_area[b_crop, ] |>
    dplyr::mutate(
      water_regime = "irrigated",
      area_ha = 40,
      surplus_n_t = 14,
      n_input_std_t = 14
    )
  gs_area$area_ha[b_crop] <- 60
  gs_area$surplus_n_t[b_crop] <- 1
  gs_area$n_input_std_t[b_crop] <- 1
  gs_area <- dplyr::bind_rows(gs_area, irrigated)
  gs_pol <- gs_area |>
    dplyr::mutate(polity_code = paste0("POL-", .data$area_code)) |>
    dplyr::select(-"area_code")

  gs_grid_area <- suppressMessages(whep::build_n_boundary_exceedance(
    surplus = gs_area,
    critical = .gs_critical(),
    land_use = "all",
    resolution = "grid",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland = .gs_grassland(),
    regime_comparison = "separate"
  ))
  gs_grid_pol <- suppressMessages(whep::build_n_boundary_exceedance(
    surplus = gs_pol,
    critical = .gs_critical(),
    land_use = "all",
    resolution = "grid",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland = .gs_grassland(),
    regime_comparison = "separate"
  ))
  testthat::expect_true("polity_code" %in% names(gs_grid_pol))
  testthat::expect_false("area_code" %in% names(gs_grid_pol))
  testthat::expect_equal(
    gs_grid_pol$exceedance_n_t,
    gs_grid_area$exceedance_n_t
  )
  testthat::expect_equal(
    sum(gs_grid_pol$exceedance_n_t),
    sum(gs_grid_area$exceedance_n_t)
  )
})

testthat::test_that("zero-area unpressured units and empty parts keep exact shares", {
  # Both regimes have zero area and zero pressure: rainfed gets the full share.
  both_zero <- .nbr_surplus() |>
    dplyr::mutate(area_ha = 0, surplus_n_t = 0)
  out_both <- .nbr_run("separate", surplus = both_zero)
  testthat::expect_equal(out_both$rainfed_critical_n_t, 5)
  testthat::expect_equal(out_both$irrigated_critical_n_t, 0)
  testthat::expect_equal(out_both$cell_positive_overshoot_n_t, 0)

  # Irrigated-only unit with zero area and zero pressure: first row takes share.
  irr_only <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    item_cbs_code = 2511L,
    year = 2010L,
    water_regime = "irrigated",
    area_ha = 0,
    surplus_n_t = 0,
    n_input_std_t = 1
  )
  out_irr <- .nbr_run("separate", surplus = irr_only)
  testthat::expect_equal(out_irr$irrigated_critical_n_t, 5)
  testthat::expect_equal(out_irr$rainfed_critical_n_t, 0)

  # Empty parts table keeps valid-cell zero regime totals and NA non-valid.
  empty_parts <- whep:::.nbx_regime_parts(
    tibble::tibble(
      cell_id = integer(),
      year = integer(),
      boundary_component = character(),
      water_regime = character(),
      actual_n_t = numeric(),
      area_ha = numeric()
    ),
    tibble::tibble(
      cell_id = c(1L, 2L),
      year = 2010L,
      coverage_state = c("valid", "no_rate"),
      cell_critical_n_t = c(5, NA_real_),
      cell_positive_overshoot_n_t = c(1, NA_real_)
    ),
    split = FALSE
  )
  testthat::expect_equal(nrow(empty_parts), 0L)
  cells_in <- tibble::tibble(
    cell_id = c(1L, 2L),
    year = 2010L,
    coverage_state = c("valid", "no_rate"),
    cell_critical_n_t = c(5, NA_real_),
    cell_positive_overshoot_n_t = c(1, NA_real_)
  )
  cells_out <- whep:::.nbx_regime_cells(cells_in, empty_parts, split = FALSE)
  testthat::expect_equal(cells_out$rainfed_actual_n_t, c(0, NA_real_))
  testthat::expect_equal(cells_out$irrigated_actual_n_t, c(0, NA_real_))
  testthat::expect_true(is.na(cells_out$cell_positive_overshoot_n_t[[1L]]))
  testthat::expect_null(attr(cells_out, ".internal.selfref"))
})

# ---- Offline mathematical invariants and edge cases ------------------------

testthat::test_that("separate comparison satisfies subadditivity, partition, symmetry, and scale invariants", {
  # Multi-cell fixture spanning 4 distinct regimes:
  # - Cell 1 (0.25): rainfed negative depletion (-4 t), irrigated excess (+6 t)
  # - Cell 2 (0.75): rainfed excess (+8 t), irrigated headroom (+0.5 t)
  # - Cell 3 (1.25): both parts exceed allowance
  # - Cell 4 (1.75): both parts within allowance
  surplus <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_cbs_code, ~water_regime, ~area_ha, ~surplus_n_t,
    0.25, 0.25, 1L,         2511L,          "rainfed",     50,       -4.0,
    0.25, 0.25, 1L,         2511L,          "irrigated",   50,       6.0,
    0.75, 0.25, 1L,         2511L,          "rainfed",     60,       8.0,
    0.75, 0.25, 2L,         2513L,          "irrigated",   40,       0.5,
    1.25, 0.25, 1L,         2511L,          "rainfed",     30,       4.0,
    1.25, 0.25, 1L,         2511L,          "irrigated",   70,       9.0,
    1.75, 0.25, 2L,         2513L,          "rainfed",     40,       0.5,
    1.75, 0.25, 2L,         2513L,          "irrigated",   60,       1.0
  ) |>
    dplyr::mutate(
      year = 2010L,
      n_input_std_t = abs(.data$surplus_n_t) + 2
    )
  critical <- tibble::tibble(
    lon = c(0.25, 0.75, 1.25, 1.75),
    lat = 0.25,
    value = c(50, 50, 50, 50),
    source_area_ha = 100,
    image_region = 11L,
    critical_var = "critical_n_surplus",
    critical_land_use = "ara",
    critical_threshold = "mi",
    critical_year = 2010L
  )

  netted <- whep::build_n_boundary_exceedance(
    surplus = surplus,
    critical = critical,
    land_use = "ara",
    resolution = "cell",
    actual_year = 2010L,
    critical_reference_year = 2010L,
    regime_comparison = "netted"
  )
  separate <- whep::build_n_boundary_exceedance(
    surplus = surplus,
    critical = critical,
    land_use = "ara",
    resolution = "cell",
    actual_year = 2010L,
    critical_reference_year = 2010L,
    regime_comparison = "separate"
  )

  # Non-netting inequality: separate overshoot >= netted overshoot everywhere.
  testthat::expect_true(all(
    separate$cell_positive_overshoot_n_t >=
      netted$cell_positive_overshoot_n_t - 1e-12
  ))
  # Cell 1 specifically: netted actual = +2 <= 5 -> 0 overshoot; separate
  # gives 0 (rainfed: -4 vs 2.5) + 3.5 (irrigated: 6 vs 2.5) = 3.5.
  c1_net <- netted$cell_positive_overshoot_n_t[netted$lon == 0.25]
  c1_sep <- separate$cell_positive_overshoot_n_t[separate$lon == 0.25]
  testthat::expect_equal(c1_net, 0)
  testthat::expect_equal(c1_sep, 3.5)

  # Exact partition conservation on every valid cell.
  testthat::expect_equal(
    separate$rainfed_actual_n_t + separate$irrigated_actual_n_t,
    separate$cell_actual_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    separate$rainfed_critical_n_t + separate$irrigated_critical_n_t,
    separate$cell_critical_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    separate$rainfed_positive_overshoot_n_t +
      separate$irrigated_positive_overshoot_n_t,
    separate$cell_positive_overshoot_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(separate$cell_actual_n_t, netted$cell_actual_n_t)
  testthat::expect_equal(separate$cell_critical_n_t, netted$cell_critical_n_t)
  testthat::expect_equal(
    separate$cell_signed_margin_n_t,
    netted$cell_signed_margin_n_t
  )
  testthat::expect_true(all(separate$rainfed_positive_overshoot_n_t >= 0))
  testthat::expect_true(all(separate$irrigated_positive_overshoot_n_t >= 0))

  # Scale homogeneity: multiplying area_ha by 3.7 leaves all shares and totals unchanged.
  scaled_surp <- dplyr::mutate(surplus, area_ha = .data$area_ha * 3.7)
  sep_scaled <- whep::build_n_boundary_exceedance(
    surplus = scaled_surp,
    critical = critical,
    land_use = "ara",
    resolution = "cell",
    actual_year = 2010L,
    critical_reference_year = 2010L,
    regime_comparison = "separate"
  )
  testthat::expect_equal(sep_scaled, separate, tolerance = 1e-12)

  # Row-permutation invariance.
  shuf_surp <- surplus[rev(seq_len(nrow(surplus))), ]
  sep_shuf <- whep::build_n_boundary_exceedance(
    surplus = shuf_surp,
    critical = critical,
    land_use = "ara",
    resolution = "cell",
    actual_year = 2010L,
    critical_reference_year = 2010L,
    regime_comparison = "separate"
  )
  testthat::expect_equal(
    dplyr::arrange(sep_shuf, .data$cell_id),
    dplyr::arrange(separate, .data$cell_id),
    tolerance = 1e-12
  )

  # Regime-label symmetry: swapping rainfed <-> irrigated swaps regime columns
  # while keeping cell totals invariant.
  swapped <- dplyr::mutate(
    surplus,
    water_regime = dplyr::if_else(
      .data$water_regime == "rainfed",
      "irrigated",
      "rainfed"
    )
  )
  sep_swap <- whep::build_n_boundary_exceedance(
    surplus = swapped,
    critical = critical,
    land_use = "ara",
    resolution = "cell",
    actual_year = 2010L,
    critical_reference_year = 2010L,
    regime_comparison = "separate"
  )
  testthat::expect_equal(
    sep_swap$cell_positive_overshoot_n_t,
    separate$cell_positive_overshoot_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sep_swap$rainfed_positive_overshoot_n_t,
    separate$irrigated_positive_overshoot_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sep_swap$irrigated_critical_n_t,
    separate$rainfed_critical_n_t,
    tolerance = 1e-12
  )

  # Grid, country, and image_region conservation with metric = "surplus" & "input".
  grid_sep <- whep::build_n_boundary_exceedance(
    surplus = surplus,
    critical = critical,
    land_use = "ara",
    resolution = "grid",
    actual_year = 2010L,
    critical_reference_year = 2010L,
    regime_comparison = "separate"
  )
  testthat::expect_equal(
    sum(grid_sep$exceedance_n_t) +
      sum(grid_sep$unallocated_positive_overshoot_n_t),
    sum(separate$cell_positive_overshoot_n_t),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(grid_sep$critical_n_t) + sum(grid_sep$unallocated_critical_n_t),
    sum(separate$cell_critical_n_t),
    tolerance = 1e-12
  )
  reg_sep <- whep::build_n_boundary_exceedance(
    surplus = surplus,
    critical = critical,
    land_use = "ara",
    resolution = "image_region",
    actual_year = 2010L,
    critical_reference_year = 2010L,
    regime_comparison = "separate"
  )
  testthat::expect_equal(
    sum(reg_sep$exceedance_n_t),
    sum(separate$cell_positive_overshoot_n_t),
    tolerance = 1e-12
  )

  # metric = "input" end-to-end under regime_comparison = "separate".
  crit_in <- dplyr::mutate(critical, critical_var = "critical_n_input")
  surp_in <- dplyr::mutate(surplus, n_input_t = .data$n_input_std_t)
  in_sep <- whep::build_n_boundary_exceedance(
    surplus = surp_in,
    critical = crit_in,
    metric = "input",
    land_use = "ara",
    resolution = "cell",
    actual_year = 2010L,
    critical_reference_year = 2010L,
    regime_comparison = "separate"
  )
  testthat::expect_equal(
    in_sep$rainfed_actual_n_t + in_sep$irrigated_actual_n_t,
    in_sep$cell_actual_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    in_sep$rainfed_positive_overshoot_n_t +
      in_sep$irrigated_positive_overshoot_n_t,
    in_sep$cell_positive_overshoot_n_t,
    tolerance = 1e-12
  )
})

testthat::test_that("direct regime helpers cover validation, condition ratios, split empty/partial cells, and attribution", {
  # .nbx_check_regime_rows(): 0-row missing vs present, invalid strings, netted bypass.
  empty_no_reg <- tibble::tibble(cell_id = integer())
  empty_with_reg <- tibble::tibble(
    cell_id = integer(),
    water_regime = character()
  )
  testthat::expect_error(
    whep:::.nbx_check_regime_rows(empty_no_reg, "separate"),
    class = "whep_nbx_regime_missing"
  )
  testthat::expect_true(
    whep:::.nbx_check_regime_rows(empty_with_reg, "separate")
  )
  testthat::expect_true(whep:::.nbx_check_regime_rows(empty_no_reg, "netted"))
  for (bad_reg in c("mixed", "", "Rainfed", NA_character_)) {
    testthat::expect_error(
      whep:::.nbx_check_regime_rows(
        tibble::tibble(water_regime = bad_reg),
        "separate"
      ),
      class = "whep_nbx_regime_bad"
    )
  }

  # Invalid regime_comparison argument aborts at exported entry point.
  testthat::expect_error(
    .nbr_run("bogus"),
    class = "rlang_error"
  )

  # .nbx_check_part_areas(): rejects NA, NaN, Inf, -Inf, and negative area.
  for (bad_a in c(NA_real_, NaN, Inf, -Inf, -1e-6)) {
    testthat::expect_error(
      whep:::.nbx_check_part_areas(
        tibble::tibble(cell_id = 1L, part_area_ha = bad_a)
      ),
      class = "whep_nbx_regime_area"
    )
  }

  # .nbx_regime_rows(): no component, valid component, 0-row, and conflicting dup.
  r_base <- tibble::tibble(
    cell_id = c(1L, 1L),
    polity_code = "ARM-1991-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    water_regime = c("rainfed", "irrigated")
  )
  act_nocomp <- tibble::tibble(
    cell_id = 1L,
    polity_code = "ARM-1991-2025",
    item_cbs_code = 2511L,
    year = 2010L
  )
  out_nc <- whep:::.nbx_regime_rows(r_base, act_nocomp)
  testthat::expect_true(all(is.na(out_nc$boundary_component)))

  act_comp <- dplyr::mutate(act_nocomp, boundary_component = "managed")
  out_c <- whep:::.nbx_regime_rows(r_base, act_comp)
  testthat::expect_identical(out_c$boundary_component, c("managed", "managed"))
  testthat::expect_identical(
    nrow(whep:::.nbx_regime_rows(r_base[0L, ], act_comp)),
    0L
  )

  act_conflict <- tibble::tibble(
    cell_id = c(1L, 1L),
    polity_code = "ARM-1991-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    boundary_component = c("managed", "extensive")
  )
  testthat::expect_error(
    whep:::.nbx_regime_rows(r_base, act_conflict)
  )

  # .nbx_regime_parts(): non-valid cells -> empty; condition ratio with opposite
  # signs; negative-only single pressured zero-area part; mixed zero-area + positive.
  cells_bad <- tibble::tibble(
    cell_id = c(1L, 2L),
    year = 2010L,
    coverage_state = c("no_rate", NA_character_),
    cell_critical_n_t = c(NA_real_, NA_real_)
  )
  rows_any <- tibble::tibble(
    cell_id = 1L,
    year = 2010L,
    boundary_component = NA_character_,
    water_regime = "rainfed",
    actual_n_t = 3,
    area_ha = 10
  )
  testthat::expect_identical(
    nrow(whep:::.nbx_regime_parts(rows_any, cells_bad, split = FALSE)),
    0L
  )
  # Rows only in non-valid cell while another cell is valid -> !any(keep) branch.
  cells_other <- tibble::tibble(
    cell_id = 99L,
    year = 2010L,
    coverage_state = "valid",
    cell_critical_n_t = 5
  )
  testthat::expect_identical(
    nrow(whep:::.nbx_regime_parts(rows_any, cells_other, split = FALSE)),
    0L
  )

  # Opposite-sign crop rows inside same rainfed part -> condition ratio = 4/8 = 0.5;
  # Cell 2: zero-area unit with single negative pressured irrigated row -> share = 1;
  # Cell 3: zero-area rainfed pressured (+4) + positive-area irrigated (20 ha) -> share 0/1.
  rows_multi <- tibble::tribble(
    ~cell_id, ~year, ~boundary_component, ~water_regime, ~actual_n_t, ~area_ha,
    1L,       2010L, NA_character_,       "rainfed",     6.0,         10,
    1L,       2010L, NA_character_,       "rainfed",     -2.0,        10,
    1L,       2010L, NA_character_,       "irrigated",   0.0,         20,
    2L,       2010L, NA_character_,       "rainfed",     0.0,         0,
    2L,       2010L, NA_character_,       "irrigated",   -3.0,        0,
    3L,       2010L, NA_character_,       "rainfed",     4.0,         0,
    3L,       2010L, NA_character_,       "irrigated",   1.0,         20
  )
  cells_multi <- tibble::tibble(
    cell_id = c(1L, 2L, 3L),
    year = 2010L,
    coverage_state = "valid",
    cell_critical_n_t = c(10, 5, 5)
  )
  parts_m <- whep:::.nbx_regime_parts(rows_multi, cells_multi, split = FALSE)
  # Share sums to 1 per unit and lies in [0, 1].
  share_sums <- parts_m |>
    dplyr::summarise(s = sum(.data$part_share), .by = "cell_id")
  testthat::expect_equal(share_sums$s, c(1, 1, 1), tolerance = 1e-12)
  testthat::expect_true(all(parts_m$part_share >= 0 & parts_m$part_share <= 1))

  c1_rf <- dplyr::filter(
    parts_m,
    .data$cell_id == 1L,
    .data$water_regime == "rainfed"
  )
  testthat::expect_equal(c1_rf$part_actual_n_t, 4.0)
  testthat::expect_equal(c1_rf$part_condition_ratio, 0.5)
  c2_ir <- dplyr::filter(
    parts_m,
    .data$cell_id == 2L,
    .data$water_regime == "irrigated"
  )
  testthat::expect_equal(c2_ir$part_share, 1)
  testthat::expect_equal(c2_ir$part_critical_n_t, 5)
  c3_rf <- dplyr::filter(
    parts_m,
    .data$cell_id == 3L,
    .data$water_regime == "rainfed"
  )
  testthat::expect_equal(c3_rf$part_share, 0)
  testthat::expect_equal(c3_rf$part_positive_overshoot_n_t, 4)

  # .nbx_regime_cells() with split = TRUE: empty parts and partial components.
  split_cells <- tibble::tibble(
    cell_id = c(1L, 2L),
    year = 2010L,
    coverage_state = c("valid", "no_rate"),
    use_managed = c(TRUE, FALSE),
    use_extensive = c(TRUE, FALSE),
    managed_coverage_state = c("valid", "no_rate"),
    extensive_coverage_state = c("valid", "no_rate"),
    managed_critical_n_t = c(5, NA_real_),
    extensive_critical_n_t = c(4, NA_real_),
    managed_positive_overshoot_n_t = c(2, NA_real_),
    extensive_positive_overshoot_n_t = c(1.5, NA_real_),
    cell_positive_overshoot_n_t = c(3.5, NA_real_)
  )
  out_split_empty <- whep:::.nbx_regime_cells(
    split_cells,
    whep:::.nbrp_empty_regime_parts(),
    split = TRUE
  )
  testthat::expect_equal(
    out_split_empty$cell_positive_overshoot_n_t,
    c(3.5, NA_real_)
  )
  testthat::expect_equal(out_split_empty$rainfed_actual_n_t, c(0, NA_real_))

  # Managed has parts (overshoot 6), extensive has none (keeps its own 1.5).
  m_only_parts <- whep:::.nbx_regime_parts(
    tibble::tibble(
      cell_id = 1L,
      year = 2010L,
      boundary_component = "managed",
      water_regime = "irrigated",
      actual_n_t = 11,
      area_ha = 10
    ),
    split_cells,
    split = TRUE
  )
  out_split_part <- whep:::.nbx_regime_cells(
    split_cells,
    m_only_parts,
    split = TRUE
  )
  testthat::expect_equal(
    out_split_part$managed_positive_overshoot_n_t,
    c(6, NA_real_)
  )
  testthat::expect_equal(
    out_split_part$extensive_positive_overshoot_n_t,
    c(1.5, NA_real_)
  )
  testthat::expect_equal(
    out_split_part$cell_positive_overshoot_n_t,
    c(7.5, NA_real_)
  )

  # 0-row cells in .nbx_regime_cells() and .nbx_no_regime_cols().
  out_cells0 <- whep:::.nbx_regime_cells(
    split_cells[0L, ],
    whep:::.nbrp_empty_regime_parts(),
    split = TRUE
  )
  testthat::expect_identical(nrow(out_cells0), 0L)
  testthat::expect_true(all(
    whep:::.nbx_regime_output_cols() %in% names(out_cells0)
  ))
  no_reg0 <- whep:::.nbx_no_regime_cols(tibble::tibble(cell_id = integer()))
  testthat::expect_identical(nrow(no_reg0), 0L)
  testthat::expect_true(all(
    whep:::.nbx_regime_output_cols() %in% names(no_reg0)
  ))

  # .nbx_attribution_parts() (NULL, valid parts, dup parts) and .nbx_regime_grid_cols().
  x_attr <- tibble::tibble(
    cell_id = c(1L, 1L),
    year = 2010L,
    boundary_component = NA_character_,
    water_regime = c("rainfed", NA_character_),
    unit_actual_n_t = c(5, 5),
    unit_critical_n_t = c(3, 3),
    unit_signed_margin_n_t = c(2, 2),
    unit_positive_overshoot_n_t = c(2, 2),
    unit_condition_ratio = c(1, 1)
  )
  attr_null <- whep:::.nbx_attribution_parts(x_attr, NULL) |>
    whep:::.nbx_regime_grid_cols()
  testthat::expect_equal(attr_null$part_actual_n_t, c(5, 5))
  testthat::expect_equal(attr_null$regime_actual_n_t, c(5, NA_real_))
  testthat::expect_equal(
    attr_null$regime_positive_overshoot_n_t,
    c(2, NA_real_)
  )

  dup_parts <- dplyr::bind_rows(parts_m[1L, ], parts_m[1L, ])
  testthat::expect_error(
    whep:::.nbx_attribution_parts(x_attr, dup_parts)
  )

  # data.table surplus parity and restricted provenance at resolution = "grid".
  surp_dt <- data.table::as.data.table(.nbr_surplus())
  testthat::expect_equal(
    .nbr_run("separate", "cell", surplus = surp_dt),
    .nbr_run("separate", "cell")
  )
  surp_r <- whep::whep_carry_access(
    dplyr::mutate(.nbr_surplus(), data_access = "restricted")
  )
  surp_r$data_access <- NULL
  grid_r <- .nbr_run("separate", "grid", surplus = surp_r)
  testthat::expect_identical(whep::whep_data_access(grid_r), "restricted")
  testthat::expect_null(attr(grid_r, ".internal.selfref"))
})

testthat::test_that(".nbx_regime_parts rejects row-level negative area_ha even when summed part_area_ha >= 0 (N1)", {
  surp_neg <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~water_regime, ~area_ha, ~surplus_n_t,
    1L,         2511L,          "rainfed",     -5,       1,
    2L,         2513L,          "rainfed",     20,       2,
    1L,         2511L,          "irrigated",   15,       5
  ) |>
    dplyr::mutate(
      lon = 0.25,
      lat = 0.25,
      year = 2010L,
      n_input_std_t = abs(.data$surplus_n_t) + 1
    )
  testthat::expect_error(
    .nbr_run("separate", "cell", surplus = surp_neg),
    class = "whep_nbx_regime_area"
  )

  # Uncompared cell with negative or NA area_ha is still ignored cleanly.
  rows_mix <- tibble::tribble(
    ~cell_id, ~year, ~boundary_component, ~water_regime, ~actual_n_t, ~area_ha,
    1L,       2010L, NA_character_,       "rainfed",     5,           10,
    2L,       2010L, NA_character_,       "rainfed",     3,           -5,
    2L,       2010L, NA_character_,       "irrigated",   2,           NA_real_
  )
  cells_mix <- tibble::tribble(
    ~cell_id, ~year, ~coverage_state, ~cell_critical_n_t,
    1L,       2010L, "valid",         5,
    2L,       2010L, "unrated",       NA_real_
  )
  parts_ok <- whep:::.nbx_regime_parts(rows_mix, cells_mix, split = FALSE)
  testthat::expect_identical(parts_ok$cell_id, 1L)
})

testthat::test_that(".nbx_regime_parts handles NA actual_n_t in zero-area units without base-R crash (N2)", {
  cells <- tibble::tibble(
    cell_id = 1L,
    year = 2010L,
    coverage_state = "valid",
    cell_critical_n_t = 5
  )
  rows_one_na <- tibble::tibble(
    cell_id = c(1L, 1L),
    year = 2010L,
    boundary_component = NA_character_,
    water_regime = c("rainfed", "irrigated"),
    actual_n_t = c(NA_real_, 5),
    area_ha = c(0, 0)
  )
  parts_one <- whep:::.nbx_regime_parts(rows_one_na, cells, split = FALSE)
  testthat::expect_equal(parts_one$part_share, c(0, 1))
  testthat::expect_equal(parts_one$part_critical_n_t, c(0, 5))
  testthat::expect_true(is.na(parts_one$part_signed_margin_n_t[1L]))
  testthat::expect_equal(parts_one$part_signed_margin_n_t[2L], 0)

  rows_both_na <- dplyr::mutate(rows_one_na, actual_n_t = NA_real_)
  parts_both <- whep:::.nbx_regime_parts(rows_both_na, cells, split = FALSE)
  testthat::expect_equal(parts_both$part_share, c(1, 0))

  # Direct .nbx_check_zero_area_units() with NA n_pressured does not crash.
  z_parts <- tibble::tibble(
    cell_id = 1L,
    unit_area_ha = 0,
    n_pressured = NA_integer_
  )
  testthat::expect_identical(
    whep:::.nbx_check_zero_area_units(z_parts),
    z_parts
  )
})

testthat::test_that("n_boundary_regime helpers accept data.table inputs without error or mutation (N3)", {
  rows_tbl <- tibble::tribble(
    ~cell_id, ~polity_code,    ~item_cbs_code, ~year, ~water_regime, ~actual_n_t, ~area_ha,
    1L,       "ESP-1975-2025", 2511L,          2010L, "rainfed",     2,           40,
    1L,       "ESP-1975-2025", 2511L,          2010L, "irrigated",   8,           60
  )
  actual_tbl <- tibble::tribble(
    ~cell_id, ~polity_code,    ~item_cbs_code, ~year, ~boundary_component,
    1L,       "ESP-1975-2025", 2511L,          2010L, "managed"
  )
  cells_tbl <- tibble::tribble(
    ~cell_id, ~year, ~coverage_state, ~cell_critical_n_t, ~cell_positive_overshoot_n_t,
    1L,       2010L, "valid",         5,                  5
  )

  r_dt <- data.table::as.data.table(rows_tbl)
  r_dt_orig <- data.table::copy(r_dt)
  a_dt <- data.table::as.data.table(actual_tbl)
  rr_ref <- whep:::.nbx_regime_rows(rows_tbl, actual_tbl)
  rr_dt <- whep:::.nbx_regime_rows(r_dt, a_dt)
  testthat::expect_identical(rr_dt, rr_ref)
  testthat::expect_null(attr(rr_dt, ".internal.selfref"))
  testthat::expect_identical(r_dt, r_dt_orig)

  parts_ref <- whep:::.nbx_regime_parts(
    dplyr::mutate(rows_tbl, boundary_component = NA_character_),
    cells_tbl,
    split = FALSE
  )
  parts_dt <- data.table::as.data.table(parts_ref)
  x_tbl <- dplyr::mutate(rows_tbl, boundary_component = NA_character_)
  x_dt <- data.table::as.data.table(x_tbl)
  x_dt_orig <- data.table::copy(x_dt)

  ap_ref <- whep:::.nbx_attribution_parts(x_tbl, parts_ref)
  ap_dt <- whep:::.nbx_attribution_parts(x_dt, parts_dt)
  testthat::expect_identical(ap_dt, ap_ref)
  testthat::expect_null(attr(ap_dt, ".internal.selfref"))
  testthat::expect_identical(x_dt, x_dt_orig)

  c_dt <- data.table::as.data.table(cells_tbl)
  c_dt_orig <- data.table::copy(c_dt)
  rc_ref <- whep:::.nbx_regime_cells(cells_tbl, parts_ref, split = FALSE)
  rc_dt <- whep:::.nbx_regime_cells(c_dt, parts_dt, split = FALSE)
  testthat::expect_identical(rc_dt, rc_ref)
  testthat::expect_null(attr(rc_dt, ".internal.selfref"))
  testthat::expect_identical(c_dt, c_dt_orig)
})

testthat::test_that(".nbx_regime_cells preserves non-valid rows when coverage_state is NA (N4)", {
  cells <- tibble::tibble(
    cell_id = c(1L, 2L),
    year = 2010L,
    coverage_state = c("valid", NA_character_),
    cell_critical_n_t = c(5, NA_real_),
    cell_positive_overshoot_n_t = c(2, 99)
  )
  parts <- whep:::.nbx_regime_parts(
    tibble::tibble(
      cell_id = 1L,
      year = 2010L,
      boundary_component = NA_character_,
      water_regime = "rainfed",
      actual_n_t = 7,
      area_ha = 10
    ),
    cells,
    split = FALSE
  )
  out <- whep:::.nbx_regime_cells(cells, parts, split = FALSE)
  testthat::expect_equal(out$cell_positive_overshoot_n_t, c(2, 99))
  testthat::expect_true(is.na(out$rainfed_actual_n_t[2L]))

  # Also when parts has 0 rows.
  out0 <- whep:::.nbx_regime_cells(
    cells,
    whep:::.nbrp_empty_regime_parts(),
    split = FALSE
  )
  testthat::expect_equal(out0$cell_positive_overshoot_n_t, c(NA_real_, 99))
  testthat::expect_equal(out0$rainfed_actual_n_t, c(0, NA_real_))
})
