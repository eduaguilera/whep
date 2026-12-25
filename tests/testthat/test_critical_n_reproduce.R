# calculate_critical_n(): the Schulte-Uebbing et al. (2022) critical-nitrogen
# allowances computed from their inputs (#1291). The fixture is four real
# cells of the archive's 2010 Input_files (R/toy_examples.R); the real-data
# test at the end compares every deposited layer when the archive is cached.

.critn_fixture_prep <- function(inputs = whep:::.example_critical_n_inputs()) {
  whep:::.critn_prepare(inputs)
}

.critn_forward_at <- function(prep, x) {
  whep:::.critn_forward(prep, pmax(x$x_ara, 0), pmax(x$x_igl, 0))
}

testthat::test_that("calculate_critical_n returns one row per cell and scope", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::calculate_critical_n(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c(
      "cell_id",
      "lon",
      "lat",
      "image_region",
      "critical_threshold",
      "critical_land_use",
      "area_ha",
      "critical_n_input_kgn_ha",
      "critical_n_surplus_kgn_ha",
      "current_n_input_kgn_ha",
      "current_n_surplus_kgn_ha",
      "critical_rule",
      "method_critical_n"
    )
  )
  pointblank::expect_col_vals_in_set(
    out,
    "critical_threshold",
    c("de", "sw", "gw", "mi")
  )
  pointblank::expect_col_vals_equal(out, "method_critical_n", "reproduced")
  pointblank::expect_col_vals_not_null(out, "critical_n_input_kgn_ha")
  # Arable land in three cells, intensive grassland in two, so three + two
  # + four "all" rows for each of the four thresholds.
  counts <- dplyr::count(out, .data$critical_land_use)
  testthat::expect_equal(counts$n[counts$critical_land_use == "ara"], 12L)
  testthat::expect_equal(counts$n[counts$critical_land_use == "igl"], 8L)
  testthat::expect_equal(counts$n[counts$critical_land_use == "all"], 16L)
  testthat::expect_setequal(
    unique(stats::na.omit(out$critical_rule)),
    c(
      "environmental_threshold",
      "non_agricultural_floor",
      "yield_potential_cap"
    )
  )
  testthat::expect_true(all(is.na(
    out$critical_rule[out$critical_land_use == "all"]
  )))
})

testthat::test_that("current inputs are fertiliser and manure gross of NH3", {
  prep <- .critn_fixture_prep()
  inputs <- whep:::.example_critical_n_inputs()
  # Arable-only cell: all storage NH3 belongs to arable land.
  i <- 1L
  gross <- inputs$fertilizer_net_arable_kg[i] +
    inputs$manure_net_arable_kg[i] +
    inputs$nh3_fertilizer_arable_kg[i] +
    inputs$nh3_spreading_arable_kg[i] +
    inputs$nh3_storage_kg[i]
  testthat::expect_equal(prep$x_ara[i], gross)
  testthat::expect_equal(
    prep$input_ara[i],
    gross +
      inputs$fixation_arable_kg[i] +
      prep$f_ara[i] *
        max(
          inputs$deposition_kg[i],
          inputs$nh3_fertilizer_arable_kg[i] +
            inputs$nh3_spreading_arable_kg[i] +
            inputs$nh3_storage_kg[i]
        )
  )
})

testthat::test_that("each threshold's limit is met where it binds", {
  prep <- .critn_fixture_prep()
  de <- whep:::.critn_env_deposition(prep)
  sw <- whep:::.critn_env_surface_water(prep)
  gw <- whep:::.critn_env_groundwater(prep)
  # SI Eq. 7: total emission equals the biome's critical deposition times
  # the cell area wherever the solution is positive.
  ok <- de$x_ara > 0 | de$x_igl > 0
  testthat::expect_equal(
    .critn_forward_at(prep, de)$emission[ok],
    prep$critical_deposition_kgn_ha[ok] * prep$area_total_ha[ok]
  )
  # SI Eq. 12: load to surface water equals 5 mg N/l of runoff.
  ok <- sw$x_ara > 0 | sw$x_igl > 0
  testthat::expect_true(any(ok))
  testthat::expect_equal(
    .critn_forward_at(prep, sw)$load[ok],
    5e-6 * prep$runoff_l[ok]
  )
  # SI Eq. 29 in the arable-with-extensive cell: leaching from arable land
  # equals 11.6 mg NO3-N/l of the water leaving it.
  i <- 2L
  testthat::expect_gt(gw$x_ara[i], 0)
  emission <- prep$emission_fixed[i] + prep$c_ara[i] * gw$x_ara[i]
  input <- gw$x_ara[i] + prep$fixation_arable_kg[i] + prep$f_ara[i] * emission
  leaching <- prep$fle_ag[i] *
    (1 - prep$fsro_ag[i]) *
    (1 - prep$fnup_ara[i]) *
    input
  testthat::expect_equal(
    leaching,
    11.6e-6 * (1 - prep$fsro_ag[i]) * prep$runoff_l[i] * prep$f_ara[i]
  )
})

testthat::test_that("all impacts take the lowest threshold per land use", {
  out <- whep::calculate_critical_n(example = TRUE) |>
    dplyr::filter(.data$critical_land_use != "all")
  wide <- out |>
    dplyr::select(
      "cell_id",
      "critical_land_use",
      "critical_threshold",
      "critical_n_input_kgn_ha"
    ) |>
    tidyr::pivot_wider(
      names_from = "critical_threshold",
      values_from = "critical_n_input_kgn_ha"
    )
  # Single-use cells: the minimum of the three is exactly "mi".
  single <- dplyr::filter(wide, .data$cell_id != 59642L)
  testthat::expect_equal(
    single$mi,
    pmin(single$de, single$sw, single$gw)
  )
})

testthat::test_that("the non-agricultural floor leaves fixation and deposition", {
  prep <- .critn_fixture_prep()
  out <- whep::calculate_critical_n(example = TRUE)
  # India cell, groundwater: the non-agricultural sources already exceed it.
  row <- dplyr::filter(
    out,
    .data$cell_id == 89786L,
    .data$critical_threshold == "gw",
    .data$critical_land_use == "ara"
  )
  testthat::expect_equal(row$critical_rule, "non_agricultural_floor")
  i <- 1L
  testthat::expect_equal(
    row$critical_n_input_kgn_ha,
    (prep$fixation_arable_kg[i] + prep$f_ara[i] * prep$emission_fixed[i]) /
      prep$area_arable_ha[i]
  )
})

testthat::test_that("the cut-off keeps uptake at the regional yield potential", {
  prep <- .critn_fixture_prep()
  out <- whep::calculate_critical_n(example = TRUE)
  row <- dplyr::filter(
    out,
    .data$cell_id == 61368L,
    .data$critical_threshold == "de",
    .data$critical_land_use == "ara"
  )
  testthat::expect_equal(row$critical_rule, "yield_potential_cap")
  i <- 2L
  ratios <- whep:::.critn_region_ratios()
  ratio <- ratios$ratio_arable[ratios$image_region == 2L]
  uptake_max <- prep$uptake_arable_kg[i] * ratio
  testthat::expect_equal(
    (row$critical_n_input_kgn_ha - row$critical_n_surplus_kgn_ha) *
      prep$area_arable_ha[i],
    uptake_max
  )
  # Methods Eq. 1: the input at the cut-off is uptake at yield potential over
  # current NUE (here below the 0.8 ceiling).
  testthat::expect_lt(prep$nue_ara[i], 0.8)
  testthat::expect_equal(
    row$critical_n_input_kgn_ha * prep$area_arable_ha[i],
    uptake_max / prep$nue_ara[i]
  )
})

testthat::test_that("NUE above 0.8 is capped in the cut-off", {
  inputs <- whep:::.example_critical_n_inputs()[2, ]
  # Push NUE well above 0.8 and runoff up so no threshold binds.
  inputs$uptake_arable_kg <- 0.95 *
    whep:::.critn_prepare(inputs)$input_ara
  inputs$runoff_l <- inputs$runoff_l * 100
  out <- whep::calculate_critical_n(inputs = inputs) |>
    dplyr::filter(
      .data$critical_threshold == "sw",
      .data$critical_land_use == "ara"
    )
  testthat::expect_equal(out$critical_rule, "yield_potential_cap")
  # Surplus at the cut-off is input times (1 - 0.8), not (1 - 0.95).
  testthat::expect_equal(
    out$critical_n_surplus_kgn_ha,
    0.2 * out$critical_n_input_kgn_ha
  )
})

testthat::test_that("the cut-off binds once uptake reaches yield potential", {
  inputs <- whep:::.example_critical_n_inputs()[2, ]
  inputs$uptake_arable_kg <- 0.95 * whep:::.critn_prepare(inputs)$input_ara
  prep <- whep:::.critn_prepare(inputs)
  # A critical input whose uptake (NUE 0.95) passes uptake at yield
  # potential while the input stays below the cut-off input, which divides
  # by NUE capped at 0.8. The archive cuts off here, raising the input.
  input <- prep$uptake_max_ara / 0.9
  x <- (input - prep$fixation_arable_kg - prep$f_ara * prep$emission_fixed) /
    (1 + prep$f_ara * prep$c_ara)
  testthat::expect_lt(x, prep$x_max_ara)
  out <- whep:::.critn_finish(prep, list(x_ara = x, x_igl = 0), "sw") |>
    dplyr::filter(.data$critical_land_use == "ara")
  testthat::expect_equal(out$critical_rule, "yield_potential_cap")
  testthat::expect_equal(
    out$critical_n_input_kgn_ha * prep$area_arable_ha,
    prep$uptake_max_ara / 0.8
  )
})

testthat::test_that("the cut-off counts the other land use's deposition", {
  prep <- .critn_fixture_prep()[3, ]
  testthat::expect_lt(prep$nue_igl, 0.8)
  x_ara <- prep$x_ara
  # Intensive grassland's own fertiliser plus manure stays below its
  # cut-off value, but with the NH3 arable land deposits on it the input
  # passes the cut-off input.
  push <- prep$f_igl * prep$c_ara * x_ara / (1 + prep$f_igl * prep$c_igl)
  x_igl <- prep$x_max_igl - push / 2
  out <- whep:::.critn_finish(
    prep,
    list(x_ara = x_ara, x_igl = x_igl),
    "de"
  ) |>
    dplyr::filter(.data$critical_land_use == "igl")
  testthat::expect_equal(out$critical_rule, "yield_potential_cap")
  testthat::expect_equal(
    (out$critical_n_input_kgn_ha - out$critical_n_surplus_kgn_ha) *
      prep$area_intensive_ha,
    prep$uptake_max_igl
  )
})

testthat::test_that("critical NH3 is shared by current NH3 in mixed cells", {
  inputs <- whep:::.example_critical_n_inputs()[3, ]
  # Grassland with manure only: its fertiliser share is clipped to 1e-4, so
  # its NH3 per kg is not its current NH3 over its current input.
  testthat::expect_equal(inputs$fertilizer_net_grass_kg, 0)
  prep <- whep:::.critn_prepare(inputs)
  de <- whep:::.critn_env_deposition(prep)
  nh3_ara <- prep$nh3_fer_ara + prep$nh3_man_ara
  nh3_igl <- prep$nh3_fer_igl + prep$nh3_man_igl
  allowance <- prep$limit_de - prep$emission_fixed
  testthat::expect_gt(allowance, 0)
  testthat::expect_equal(
    prep$c_igl * de$x_igl,
    allowance * nh3_igl / (nh3_ara + nh3_igl)
  )
  testthat::expect_equal(
    prep$c_ara * de$x_ara,
    allowance * nh3_ara / (nh3_ara + nh3_igl)
  )
})

testthat::test_that("a land use emitting no NH3 has no allowance", {
  inputs <- whep:::.example_critical_n_inputs()
  # Arable land of the US cell gets fertiliser that emits no NH3, and no
  # manure: the archive leaves such cells empty in every layer.
  inputs$manure_net_arable_kg[2] <- 0
  inputs$nh3_fertilizer_arable_kg[2] <- 0
  inputs$nh3_spreading_arable_kg[2] <- 0
  out <- whep::calculate_critical_n(inputs = inputs)
  arable <- dplyr::filter(out, .data$critical_land_use == "ara")
  testthat::expect_false(61368L %in% arable$cell_id)
  testthat::expect_true(all(is.finite(out$critical_n_input_kgn_ha)))
  testthat::expect_true(89786L %in% arable$cell_id)
})

testthat::test_that("arable land without uptake leaves a mixed cell empty", {
  inputs <- whep:::.example_critical_n_inputs()
  # Archive cell 72198: arable land with fertiliser and manure but no crop
  # uptake next to intensive grassland. Its NUE, cut-off and so the NH3 it
  # deposits on the grassland are undefined; the archive has no value for
  # either land use, and none may come out as NaN.
  inputs$uptake_arable_kg[3] <- 0
  out <- whep::calculate_critical_n(inputs = inputs)
  testthat::expect_false(59642L %in% out$cell_id)
  testthat::expect_false(anyNA(out$critical_n_input_kgn_ha))
  testthat::expect_false(anyNA(out$critical_n_surplus_kgn_ha))
  testthat::expect_true(61591L %in% out$cell_id)
})

testthat::test_that("the fertiliser share is clipped to [1e-4, 1 - 1e-4]", {
  inputs <- whep:::.example_critical_n_inputs()[1, ]
  inputs$manure_net_arable_kg <- 0
  inputs$nh3_spreading_arable_kg <- 0
  inputs$nh3_storage_kg <- 0
  prep <- whep:::.critn_prepare(inputs)
  fertilizer <- inputs$fertilizer_net_arable_kg +
    inputs$nh3_fertilizer_arable_kg
  testthat::expect_equal(
    prep$c_ara,
    (1 - 1e-4) * inputs$nh3_fertilizer_arable_kg / fertilizer
  )
})

testthat::test_that("a cell without agricultural leaching has no allowance", {
  inputs <- whep:::.example_critical_n_inputs()
  inputs$leaching_ag_kg[2] <- 0
  out <- whep::calculate_critical_n(inputs = inputs)
  testthat::expect_false(61368L %in% out$cell_id)
  testthat::expect_true(all(c(89786L, 59642L, 61591L) %in% out$cell_id))
})

testthat::test_that("yield-gap ratios round to Supplementary Table 5", {
  ratios <- whep:::.critn_region_ratios()
  testthat::expect_equal(ratios$image_region, 1:26)
  testthat::expect_equal(round(ratios$ratio_arable, 2), ratios$ratio_arable_si)
  # Table 5 note 6: grassland uptake never falls below current uptake.
  testthat::expect_equal(
    round(ratios$ratio_grass, 2),
    pmax(1, ratios$ratio_grass_si),
    tolerance = 0.006
  )
  testthat::expect_true(all(ratios$ratio_grass >= 1))
})

testthat::test_that("critical deposition follows Supplementary Table 2", {
  rates <- whep:::.critn_biome_rates()
  testthat::expect_equal(rates$biome, 7:20)
  testthat::expect_equal(
    rates$critical_deposition_kgn_ha,
    c(5, 10, 10, 7.5, 7.5, 12.5, 12.5, 10, 17.5, 5, 7.5, 15, 20, 20)
  )
})

testthat::test_that("absent runoff is refused although its limit reconciles", {
  inputs <- whep:::.example_critical_n_inputs()
  inputs$runoff_l <- 0
  prep <- whep:::.critn_prepare(inputs)
  expect_supplied_guard(
    identity = isTRUE(all.equal(prep$limit_sw, 5e-6 * prep$runoff_l)),
    guard = whep::calculate_critical_n(inputs = inputs)
  )
})

testthat::test_that("a missing flow on agricultural land aborts", {
  inputs <- whep:::.example_critical_n_inputs()
  inputs$nh3_storage_kg[1] <- NA_real_
  testthat::expect_error(
    whep::calculate_critical_n(inputs = inputs),
    class = "whep_critn_missing_input"
  )
  testthat::expect_error(
    whep::calculate_critical_n(inputs = dplyr::select(inputs, -"runoff_l")),
    "runoff_l"
  )
})

testthat::test_that("read_critical_n stamps a reproduced layer", {
  tmp <- withr::local_tempdir()
  .critical_n_write_asc(tmp)
  reproduced <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 0.75,
    critical_threshold = "mi",
    critical_land_use = "all",
    critical_n_input_kgn_ha = c(90, 80),
    critical_n_surplus_kgn_ha = c(30, 20),
    current_n_surplus_kgn_ha = c(50, 10)
  )
  testthat::local_mocked_bindings(
    calculate_critical_n = function(...) reproduced
  )
  surplus <- whep::read_critical_n(
    "critical_n_surplus",
    dir = tmp,
    method = "reproduced"
  )
  testthat::expect_equal(surplus$value, c(30, 20))
  testthat::expect_equal(unique(surplus$method_critical_n), "reproduced")
  testthat::expect_match(unique(surplus$critical_source), "recomputed by WHEP")
  testthat::expect_equal(surplus$source_area_ha, c(110, 220))
  exceedance <- whep::read_critical_n(
    "exceedance",
    dir = tmp,
    method = "reproduced"
  )
  testthat::expect_equal(exceedance$value, c(20, -10))
  input <- whep::read_critical_n(
    "critical_n_input",
    dir = tmp,
    method = "reproduced"
  )
  testthat::expect_equal(input$value, c(90, 80))
})

testthat::test_that("mixed-cell groundwater scales the other land use by its leaching ratio", {
  inputs <- whep:::.example_critical_n_inputs()[3, ]
  # Lower runoff and arable fertiliser so both arable and intensive grassland
  # exceed their groundwater leaching limits (0 < r < 1), neither floored nor
  # cut off.
  inputs$runoff_l <- inputs$runoff_l * 0.2
  inputs$fertilizer_net_arable_kg <- inputs$fertilizer_net_arable_kg * 0.25
  prep <- whep:::.critn_prepare(inputs)
  per_a <- prep$fle_ag * (1 - prep$fsro_ag) * (1 - prep$fnup_ara)
  per_i <- prep$fle_ag * (1 - prep$fsro_ag) * (1 - prep$fnup_igl)
  r_ara <- prep$limit_gw_ara / (per_a * prep$input_ara)
  r_igl <- prep$limit_gw_igl / (per_i * prep$input_igl)
  testthat::expect_gt(r_ara, 0)
  testthat::expect_lt(r_ara, 1)
  testthat::expect_gt(r_igl, 0)
  testthat::expect_lt(r_igl, 1)

  nh3_ara <- prep$nh3_fer_ara + prep$nh3_man_ara
  nh3_igl <- prep$nh3_fer_igl + prep$nh3_man_igl
  x_ara <- whep:::.critn_solve_leaching(prep, "ara", nh3_igl * r_igl)
  x_igl <- whep:::.critn_solve_leaching(prep, "igl", nh3_ara * r_ara)
  em_fin <- prep$emission_fixed + prep$c_ara * x_ara + prep$c_igl * x_igl

  out <- whep::calculate_critical_n(inputs = inputs) |>
    dplyr::filter(.data$critical_threshold == "gw")
  ara <- dplyr::filter(out, .data$critical_land_use == "ara")
  igl <- dplyr::filter(out, .data$critical_land_use == "igl")
  testthat::expect_equal(ara$critical_rule, "environmental_threshold")
  testthat::expect_equal(igl$critical_rule, "environmental_threshold")
  testthat::expect_equal(
    ara$critical_n_input_kgn_ha,
    (x_ara + prep$fixation_arable_kg + prep$f_ara * em_fin) /
      prep$area_arable_ha
  )
  testthat::expect_equal(
    igl$critical_n_input_kgn_ha,
    (x_igl + prep$fixation_intensive_kg + prep$f_igl * em_fin) /
      prep$area_intensive_ha
  )
  # Pre-cut uptake equals current NUE times the leaching-limit input.
  testthat::expect_equal(
    (ara$critical_n_input_kgn_ha - ara$critical_n_surplus_kgn_ha) *
      prep$area_arable_ha,
    prep$nue_ara * (prep$limit_gw_ara / per_a)
  )
  testthat::expect_equal(
    (igl$critical_n_input_kgn_ha - igl$critical_n_surplus_kgn_ha) *
      prep$area_intensive_ha,
    prep$nue_igl * (prep$limit_gw_igl / per_i)
  )
})

testthat::test_that("mixed-cell groundwater holds a non-exceeding neighbour at current NH3", {
  # Cell 59642 itself has arable exceeding (0 < r_ara < 1) and intensive
  # grassland below its leaching limit (r_igl > 1, cut off at yield potential).
  inputs <- whep:::.example_critical_n_inputs()[3, ]
  prep <- whep:::.critn_prepare(inputs)
  per_a <- prep$fle_ag * (1 - prep$fsro_ag) * (1 - prep$fnup_ara)
  per_i <- prep$fle_ag * (1 - prep$fsro_ag) * (1 - prep$fnup_igl)
  r_ara <- prep$limit_gw_ara / (per_a * prep$input_ara)
  r_igl <- prep$limit_gw_igl / (per_i * prep$input_igl)
  testthat::expect_gt(r_ara, 0)
  testthat::expect_lt(r_ara, 1)
  testthat::expect_gt(r_igl, 1)

  nh3_igl <- prep$nh3_fer_igl + prep$nh3_man_igl
  x_ara <- whep:::.critn_solve_leaching(prep, "ara", nh3_igl)
  em_fin <- prep$emission_fixed +
    prep$c_ara * x_ara +
    prep$c_igl * prep$x_max_igl
  em_up_ara <- prep$emission_fixed + prep$c_ara * x_ara + nh3_igl * r_igl

  out <- whep::calculate_critical_n(inputs = inputs) |>
    dplyr::filter(.data$critical_threshold == "gw")
  ara <- dplyr::filter(out, .data$critical_land_use == "ara")
  igl <- dplyr::filter(out, .data$critical_land_use == "igl")
  testthat::expect_equal(ara$critical_rule, "environmental_threshold")
  testthat::expect_equal(igl$critical_rule, "yield_potential_cap")
  testthat::expect_equal(
    ara$critical_n_input_kgn_ha,
    (x_ara + prep$fixation_arable_kg + prep$f_ara * em_fin) /
      prep$area_arable_ha
  )
  testthat::expect_equal(
    (ara$critical_n_input_kgn_ha - ara$critical_n_surplus_kgn_ha) *
      prep$area_arable_ha,
    prep$nue_ara * (x_ara + prep$fixation_arable_kg + prep$f_ara * em_up_ara)
  )
})

testthat::test_that("mixed-cell groundwater never cuts off a floored land use and cuts negative pre-cut uptake", {
  # Case 1: arable has fnup > 1 (negative r_ara), forcing arable to the floor
  # while intensive grassland has positive x_raw and negative pre-cut uptake.
  inputs <- whep:::.example_critical_n_inputs()[3, ]
  base_prep <- whep:::.critn_prepare(inputs)
  inputs$uptake_arable_kg <- 1.005 * base_prep$input_ara
  inputs$runoff_l <- inputs$runoff_l * 2.5
  out <- whep::calculate_critical_n(inputs = inputs) |>
    dplyr::filter(.data$critical_threshold == "gw")
  ara <- dplyr::filter(out, .data$critical_land_use == "ara")
  igl <- dplyr::filter(out, .data$critical_land_use == "igl")
  testthat::expect_equal(ara$critical_rule, "non_agricultural_floor")
  testthat::expect_equal(igl$critical_rule, "yield_potential_cap")

  # Case 2: arable has large positive r_ara while intensive grassland is
  # floored (x_raw <= 0); large r_ara lifts pre-cut uptake above uptake_max
  # but must not promote a floored land use to yield_potential_cap.
  inputs2 <- whep:::.example_critical_n_inputs()[3, ]
  base_prep2 <- whep:::.critn_prepare(inputs2)
  inputs2$uptake_arable_kg <- 0.9999 *
    base_prep2$input_ara *
    (1 - base_prep2$fsro_ag)
  inputs2$runoff_l <- inputs2$runoff_l * 0.04
  prep2 <- whep:::.critn_prepare(inputs2)
  gw2 <- whep:::.critn_env_groundwater(prep2)
  testthat::expect_lt(gw2$x_igl, 0)
  pre2 <- prep2$emission_fixed + gw2$other_up_igl
  testthat::expect_gte(
    prep2$nue_igl * (prep2$fixation_intensive_kg + prep2$f_igl * pre2),
    prep2$uptake_max_igl
  )
  out2 <- whep::calculate_critical_n(inputs = inputs2) |>
    dplyr::filter(.data$critical_threshold == "gw")
  igl2 <- dplyr::filter(out2, .data$critical_land_use == "igl")
  testthat::expect_equal(igl2$critical_rule, "non_agricultural_floor")
})

testthat::test_that("mixed-cell groundwater guards 0 * Inf when neighbour has no NH3 and zero leaching denominator", {
  inputs <- whep:::.example_critical_n_inputs()[3, ]
  base_prep <- whep:::.critn_prepare(inputs)
  # Intensive grassland emits zero NH3 and has fnup_igl == 1 (per_in == 0,
  # making r_igl Inf); arable land must still produce a finite allowance.
  inputs$nh3_fertilizer_intensive_kg <- 0
  inputs$nh3_spreading_intensive_kg <- 0
  inputs$nh3_grazing_intensive_kg <- 0
  inputs$manure_net_intensive_kg <- 0
  inputs$fertilizer_net_grass_kg <- 1e5
  prep_zero <- whep:::.critn_prepare(inputs)
  inputs$uptake_intensive_kg <- prep_zero$input_igl * (1 - prep_zero$fsro_ag)
  out <- whep::calculate_critical_n(inputs = inputs) |>
    dplyr::filter(
      .data$critical_threshold == "gw",
      .data$critical_land_use == "ara"
    )
  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_true(is.finite(out$critical_n_input_kgn_ha))
  testthat::expect_true(is.finite(out$critical_n_surplus_kgn_ha))
})

testthat::test_that("all-impacts in mixed cells carries the binding threshold's pre-cut uptake", {
  # With desert critical deposition (5 kg N/ha), groundwater strictly binds
  # arable land while deposition strictly binds intensive grassland.
  inputs <- whep:::.example_critical_n_inputs()[3, ]
  inputs$biome <- 16L
  out <- whep::calculate_critical_n(inputs = inputs)
  mi_ara <- dplyr::filter(
    out,
    .data$critical_threshold == "mi",
    .data$critical_land_use == "ara"
  )
  gw_ara <- dplyr::filter(
    out,
    .data$critical_threshold == "gw",
    .data$critical_land_use == "ara"
  )
  # The reported input differs between "gw" and "mi" because intensive
  # grassland's final NH3 emission is lower under "de" than under "gw", yet
  # arable land's pre-cut uptake in "mi" still equals its groundwater uptake.
  testthat::expect_lt(
    mi_ara$critical_n_input_kgn_ha,
    gw_ara$critical_n_input_kgn_ha
  )
  testthat::expect_equal(
    mi_ara$critical_n_input_kgn_ha - mi_ara$critical_n_surplus_kgn_ha,
    gw_ara$critical_n_input_kgn_ha - gw_ara$critical_n_surplus_kgn_ha
  )
})

testthat::test_that("read_critical_n refuses a layer it cannot reproduce", {
  testthat::expect_error(
    whep::read_critical_n(
      "threshold_exceedance",
      method = "reproduced",
      example = TRUE
    ),
    class = "whep_critn_method_unsupported"
  )
  testthat::expect_error(
    whep::read_critical_n(method = "recomputed", example = TRUE),
    "method"
  )
})

testthat::test_that("calculate_critical_n reproduces the deposited layers", {
  dir <- .real_critn_dir()
  out <- whep::calculate_critical_n(dir = dir)
  root <- whep:::.critn_root_path(dir)
  # Cells with one reducible land use, with or without extensive grassland.
  single <- whep:::.critn_read_inputs(root) |>
    dplyr::filter(
      (.data$area_arable_ha > 0) + (.data$area_intensive_ha > 0) == 1L
    ) |>
    dplyr::pull("cell_id")
  layers <- tidyr::expand_grid(
    threshold = c("de", "sw", "gw", "mi"),
    land_use = c("ara", "igl", "all"),
    var = c("critical_n_input", "critical_n_surplus")
  )
  cells <- purrr::pmap(layers, \(threshold, land_use, var) {
    archive <- whep::read_critical_n(var, threshold, land_use, dir = dir)
    ours <- dplyr::filter(
      out,
      .data$critical_threshold == .env$threshold,
      .data$critical_land_use == .env$land_use
    )
    value <- if (var == "critical_n_input") {
      ours$critical_n_input_kgn_ha
    } else {
      ours$critical_n_surplus_kgn_ha
    }
    dplyr::full_join(
      dplyr::select(archive, "cell_id", "source_area_ha", archive = "value"),
      tibble::tibble(cell_id = ours$cell_id, reproduced = value),
      by = "cell_id"
    ) |>
      dplyr::mutate(
        threshold = threshold,
        land_use = land_use,
        var = var,
        single = .data$cell_id %in% single,
        diff = abs(.data$reproduced - .data$archive)
      )
  }) |>
    purrr::list_rbind()
  # Every deposited cell gets a value, and no other cell does.
  testthat::expect_false(anyNA(cells$archive))
  testthat::expect_false(anyNA(cells$reproduced))
  # Cells with one reducible land use follow the printed equations within
  # 0.01 kg N/ha (the rasters carry 0.001) in every per-threshold layer.
  per_threshold <- dplyr::filter(cells, .data$threshold != "mi")
  testthat::expect_lt(max(per_threshold$diff[per_threshold$single]), 0.01)
  # Deposition is exact in every cell, mixed ones included; surface water
  # departs in only 2 of 28,881 cells; groundwater reproduces all 11,432
  # mixed cells within 0.08% relative (99.9%+ within 0.01 kg N/ha, max
  # absolute diff < 0.1 kg N/ha on the -9,941 kg/ha Pampas cells).
  de <- dplyr::filter(cells, .data$threshold == "de")
  testthat::expect_lt(max(de$diff), 0.005)
  sw <- dplyr::filter(cells, .data$threshold == "sw")
  testthat::expect_gt(mean(sw$diff <= 0.01), 0.999)
  gw <- dplyr::filter(cells, .data$threshold == "gw")
  testthat::expect_gt(mean(gw$diff <= 0.01), 0.999)
  testthat::expect_lt(max(gw$diff), 0.1)
  testthat::expect_lt(max(gw$diff / pmax(abs(gw$archive), 1)), 0.001)
  # All impacts in single-use cells departs only where the archive takes the
  # surface-water value although deposition and groundwater sit lower, at
  # the non-agricultural floor (see .critn_resolve_minimum()): 53 cells, each
  # in the arable and the all-land layer.
  wide <- cells |>
    dplyr::filter(.data$single, .data$var == "critical_n_input") |>
    dplyr::select(
      "cell_id",
      "land_use",
      "threshold",
      "archive",
      "reproduced"
    ) |>
    tidyr::pivot_wider(
      names_from = "threshold",
      values_from = c("archive", "reproduced")
    )
  off <- dplyr::filter(
    wide,
    abs(.data$reproduced_mi - .data$archive_mi) > 0.01
  )
  testthat::expect_equal(nrow(off), 2L * 53L)
  testthat::expect_equal(off$archive_mi, off$archive_sw)
  testthat::expect_equal(off$reproduced_mi, off$reproduced_de)
  testthat::expect_equal(off$reproduced_mi, off$reproduced_gw)
  testthat::expect_true(all(off$reproduced_mi < off$archive_sw))
  # Every deposited layer reproduces at least 99.7% of cells within
  # 0.01 kg N/ha and global totals within 0.15% (remaining "mi" gap is the
  # deliberate 57-cell tie-artifact refusal).
  gate <- cells |>
    dplyr::summarise(
      within_001 = mean(.data$diff <= 0.01),
      total_ratio = sum(.data$reproduced * .data$source_area_ha) /
        sum(.data$archive * .data$source_area_ha),
      .by = c("threshold", "land_use", "var")
    )
  testthat::expect_true(all(gate$within_001 >= 0.997))
  testthat::expect_true(all(abs(gate$total_ratio - 1) < 0.0015))
})

testthat::test_that(".critn_ifelse matches dplyr::if_else across NA conditions and scalar/vector branches", {
  cond <- c(TRUE, FALSE, NA, TRUE, FALSE)
  yes_v <- c(10, 20, 30, 40, 50)
  no_v <- c(1, 2, 3, 4, 5)
  testthat::expect_identical(
    whep:::.critn_ifelse(cond, yes_v, no_v),
    dplyr::if_else(cond, yes_v, no_v)
  )
  testthat::expect_identical(
    whep:::.critn_ifelse(cond, "a", "b"),
    dplyr::if_else(cond, "a", "b")
  )
})

testthat::test_that("calculate_critical_n carries restricted-input provenance and avoids .internal.selfref leaks", {
  inp_r <- whep::whep_carry_access(
    dplyr::mutate(
      whep:::.example_critical_n_inputs(),
      data_access = "restricted"
    )
  )
  out_r <- whep::calculate_critical_n(inputs = inp_r)
  testthat::expect_true(inherits(out_r, "whep_restricted_tbl"))
  testthat::expect_identical(whep::whep_data_access(out_r), "restricted")
  testthat::expect_null(attr(out_r, ".internal.selfref"))
})

testthat::test_that("calculate_critical_n handles 0-row and non-agricultural inputs cleanly", {
  ex <- whep:::.example_critical_n_inputs()

  empty_out <- whep::calculate_critical_n(inputs = ex[0L, ])
  testthat::expect_identical(nrow(empty_out), 0L)
  testthat::expect_identical(
    names(empty_out),
    c(
      "cell_id",
      "lon",
      "lat",
      "image_region",
      "critical_threshold",
      "critical_land_use",
      "area_ha",
      "critical_n_input_kgn_ha",
      "critical_n_surplus_kgn_ha",
      "current_n_input_kgn_ha",
      "current_n_surplus_kgn_ha",
      "critical_rule",
      "method_critical_n"
    )
  )
  testthat::expect_null(attr(empty_out, ".internal.selfref"))

  tag_r <- whep::whep_carry_access(
    dplyr::mutate(ex[1L, ], data_access = "restricted")
  )
  empty_r <- whep::whep_carry_access(ex[0L, ], tag_r)
  empty_r_out <- whep::calculate_critical_n(inputs = empty_r)
  testthat::expect_identical(nrow(empty_r_out), 0L)
  testthat::expect_identical(whep::whep_data_access(empty_r_out), "restricted")

  # Natural-only cell yields 0 rows without failing input guards.
  nat_only <- ex[1L, ]
  nat_only$area_arable_ha <- 0
  nat_only$area_intensive_ha <- 0
  testthat::expect_identical(
    nrow(whep::calculate_critical_n(inputs = nat_only)),
    0L
  )

  # Missing flows on non-agricultural rows alongside valid agricultural rows
  # are ignored rather than tripping the agricultural NA check.
  nat_na <- nat_only
  nat_na$cell_id <- 999999L
  nat_na$nh3_storage_kg <- NA_real_
  nat_na$runoff_l <- NA_real_
  na_area <- nat_only
  na_area$cell_id <- 999998L
  na_area$area_arable_ha <- NA_real_
  na_area$area_intensive_ha <- NA_real_
  na_area$deposition_kg <- NA_real_
  mixed <- dplyr::bind_rows(ex[1L, ], nat_na, na_area)
  out_mixed <- whep::calculate_critical_n(inputs = mixed)
  testthat::expect_identical(unique(out_mixed$cell_id), ex$cell_id[1L])
})

testthat::test_that("calculate_critical_n refuses zero leaching, deposition, and uptake", {
  ex <- whep:::.example_critical_n_inputs()

  no_leach <- ex
  no_leach$leaching_ag_kg <- 0
  testthat::expect_error(
    whep::calculate_critical_n(inputs = no_leach),
    class = "whep_absent_input"
  )

  no_dep <- ex
  no_dep$deposition_kg <- 0
  testthat::expect_error(
    whep::calculate_critical_n(inputs = no_dep),
    class = "whep_absent_input"
  )

  no_up <- ex
  no_up$uptake_arable_kg <- 0
  no_up$uptake_intensive_kg <- 0
  testthat::expect_error(
    whep::calculate_critical_n(inputs = no_up),
    class = "whep_absent_input"
  )
})

testthat::test_that("calculate_critical_n archive orchestration honours verify_source", {
  ex <- whep:::.example_critical_n_inputs()
  state <- new.env(parent = emptyenv())
  state$verified_paths <- NULL
  state$verify_calls <- 0L
  state$read_root <- NULL

  testthat::local_mocked_bindings(
    .resolve_critical_n_dir = function(dir) "/mock/dir",
    .critn_root_path = function(dir) file.path(dir, "root"),
    .critn_verify_paths = function(root, paths) {
      state$verify_calls <- state$verify_calls + 1L
      state$verified_paths <- paths
      invisible(NULL)
    },
    .critn_read_inputs = function(root) {
      state$read_root <- root
      ex
    },
    .package = "whep"
  )

  ref <- whep::calculate_critical_n(inputs = ex)
  out_ver <- whep::calculate_critical_n(dir = "ignored", verify_source = TRUE)
  testthat::expect_identical(out_ver, ref)
  testthat::expect_identical(state$verify_calls, 1L)
  testthat::expect_identical(state$read_root, "/mock/dir/root")
  testthat::expect_identical(
    state$verified_paths,
    whep:::.critn_input_paths()
  )
  testthat::expect_identical(
    length(whep:::.critn_input_paths()),
    nrow(whep:::.critn_input_specs())
  )

  out_nover <- whep::calculate_critical_n(
    dir = "ignored",
    verify_source = FALSE
  )
  testthat::expect_identical(out_nover, ref)
  testthat::expect_identical(state$verify_calls, 1L)
})

testthat::test_that(".critn_read_vector and .critn_read_inputs parse canonical grids and abort on bad rasters", {
  tmp <- withr::local_tempdir()
  testthat::expect_error(
    whep:::.critn_read_vector(file.path(tmp, "missing.asc")),
    "not found"
  )

  bad_grid <- file.path(tmp, "bad.asc")
  writeLines(
    c(
      "ncols 2",
      "nrows 2",
      "xllcorner -180",
      "yllcorner -90",
      "cellsize 0.5",
      "NODATA_value -9999",
      "1 2",
      "3 4"
    ),
    bad_grid
  )
  testthat::expect_error(
    whep:::.critn_read_vector(bad_grid),
    "canonical 0.5-degree grid"
  )

  # Valid minimal 720x360 ESRI ASCII raster with NODATA -> NA_real_.
  good_grid <- file.path(tmp, "good.asc")
  n_cells <- 720L * 360L
  vals <- rep(-9999, n_cells)
  vals[c(1L, n_cells)] <- c(12.5, 42)
  writeLines(
    c(
      "ncols 720",
      "nrows 360",
      "xllcorner -180",
      "yllcorner -90",
      "cellsize 0.5",
      "NODATA_value -9999",
      paste(vals, collapse = " ")
    ),
    good_grid
  )
  parsed <- whep:::.critn_read_vector(good_grid)
  testthat::expect_identical(length(parsed), n_cells)
  testthat::expect_identical(parsed[1L], 12.5)
  testthat::expect_identical(parsed[n_cells], 42)
  testthat::expect_true(all(is.na(parsed[c(2L, n_cells - 1L)])))

  # .critn_read_inputs() computes canonical lon/lat and integer types.
  testthat::local_mocked_bindings(
    .critn_read_vector = function(path) {
      out <- rep(NA_real_, n_cells)
      nm <- sub("\\.asc$", "", basename(path))
      val <- if (nm == "gnlct") {
        12
      } else if (nm == "image_region28") {
        11
      } else {
        100
      }
      out[c(1L, n_cells)] <- val
      out
    },
    .package = "whep"
  )
  tbl <- whep:::.critn_read_inputs(tmp)
  testthat::expect_identical(tbl$cell_id, c(1L, n_cells))
  testthat::expect_equal(tbl$lon, c(-179.75, 179.75))
  testthat::expect_equal(tbl$lat, c(89.75, -89.75))
  testthat::expect_identical(tbl$biome, c(12L, 12L))
  testthat::expect_identical(tbl$image_region, c(11L, 11L))
})

testthat::test_that("forward model, scope aggregation, storage NH3, and row ordering satisfy conservation invariants", {
  ex <- whep:::.example_critical_n_inputs()
  prep <- whep:::.critn_prepare(ex)

  # Forward model at current inputs reproduces current deposition and surface
  # water load exactly on cells whose fertiliser share is strictly interior.
  fwd <- whep:::.critn_forward(prep, prep$x_ara, prep$x_igl)
  cur_load <- ex$surface_runoff_ag_kg +
    ex$surface_runoff_natural_kg +
    ex$groundwater_ag_kg +
    ex$groundwater_natural_kg +
    ex$erosion_ag_kg +
    ex$erosion_natural_kg +
    ex$wastewater_kg +
    ex$allochthonous_kg +
    ex$aquaculture_kg +
    ex$deposition_water_kg
  # Cell 1 (India) and cell 2 (US) have interior arable shares and no igl.
  testthat::expect_equal(fwd$emission[1:2], prep$deposition_corr[1:2])
  testthat::expect_equal(fwd$load[1:2], cur_load[1:2])

  # Storage NH3 conservation across arable, intensive and extensive partitions,
  # including zero net manure cells (no NaN propagation).
  no_man <- ex[1L, ]
  no_man$manure_net_arable_kg <- 0
  no_man$manure_net_intensive_kg <- 0
  no_man$manure_net_extensive_kg <- 0
  prep_nm <- whep:::.critn_prepare(no_man)
  testthat::expect_identical(prep_nm$storage_ara, 0)
  testthat::expect_identical(prep_nm$storage_igl, 0)
  testthat::expect_true(is.finite(prep_nm$x_ara))

  # Scope "all" equals the exact area-weighted sum of defined ara + igl across
  # every threshold, and equals the sole land use on single-use cells.
  out <- whep::calculate_critical_n(inputs = ex)
  for (th in c("de", "sw", "gw", "mi")) {
    sub <- dplyr::filter(out, .data$critical_threshold == .env$th)
    mix_all <- dplyr::filter(
      sub,
      .data$cell_id == 59642L,
      .data$critical_land_use == "all"
    )
    mix_parts <- dplyr::filter(
      sub,
      .data$cell_id == 59642L,
      .data$critical_land_use != "all"
    )
    testthat::expect_equal(mix_all$area_ha, sum(mix_parts$area_ha))
    testthat::expect_equal(
      mix_all$critical_n_input_kgn_ha * mix_all$area_ha,
      sum(mix_parts$critical_n_input_kgn_ha * mix_parts$area_ha)
    )
    testthat::expect_equal(
      mix_all$critical_n_surplus_kgn_ha * mix_all$area_ha,
      sum(mix_parts$critical_n_surplus_kgn_ha * mix_parts$area_ha)
    )
    testthat::expect_equal(
      mix_all$current_n_input_kgn_ha * mix_all$area_ha,
      sum(mix_parts$current_n_input_kgn_ha * mix_parts$area_ha)
    )
    testthat::expect_equal(
      mix_all$current_n_surplus_kgn_ha * mix_all$area_ha,
      sum(mix_parts$current_n_surplus_kgn_ha * mix_parts$area_ha)
    )

    # Intensive-grassland-only cell (61591): "all" matches "igl" identically.
    igl_row <- dplyr::filter(
      sub,
      .data$cell_id == 61591L,
      .data$critical_land_use == "igl"
    )
    igl_all <- dplyr::filter(
      sub,
      .data$cell_id == 61591L,
      .data$critical_land_use == "all"
    )
    testthat::expect_equal(igl_all$area_ha, igl_row$area_ha)
    testthat::expect_equal(
      igl_all$critical_n_input_kgn_ha,
      igl_row$critical_n_input_kgn_ha
    )
    testthat::expect_equal(
      igl_all$critical_n_surplus_kgn_ha,
      igl_row$critical_n_surplus_kgn_ha
    )
  }

  # Row-order invariance: shuffled inputs produce identical allowances per key.
  ord <- c("cell_id", "critical_threshold", "critical_land_use")
  out_shuf <- whep::calculate_critical_n(inputs = ex[c(4L, 2L, 1L, 3L), ]) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(ord)))
  out_ref <- dplyr::arrange(out, dplyr::across(dplyr::all_of(ord)))
  testthat::expect_equal(out_shuf, out_ref)

  # Mixed cell where arable has zero fertiliser and manure keeps igl defined.
  zero_ara <- ex[3L, ]
  zero_ara$fertilizer_net_arable_kg <- 0
  zero_ara$manure_net_arable_kg <- 0
  zero_ara$nh3_fertilizer_arable_kg <- 0
  zero_ara$nh3_spreading_arable_kg <- 0
  out_za <- whep::calculate_critical_n(inputs = zero_ara)
  testthat::expect_false("ara" %in% out_za$critical_land_use)
  testthat::expect_setequal(unique(out_za$critical_land_use), c("igl", "all"))
  testthat::expect_true(all(is.finite(out_za$critical_n_input_kgn_ha)))
})

testthat::test_that("tie-breaking order and low-level critn helpers guard edge cases", {
  # .critn_pick_threshold breaks ties in de -> sw -> gw order; gw wins only
  # when strictly below both de and sw.
  mk <- function(fl, pre, cut, fn) {
    list(floor_ara = fl, pre_ara = pre, cut_ara = cut, final_ara = fn)
  }
  resolved <- list(
    de = mk(
      c(0, 5, 10, 10),
      c(1, 1, 1, 1),
      c(FALSE, FALSE, FALSE, TRUE),
      c(0, 5, 10, 8)
    ),
    sw = mk(
      c(0, 0, 10, 20),
      c(2, 2, 2, 2),
      c(FALSE, FALSE, FALSE, FALSE),
      c(0, 0, 10, 20)
    ),
    gw = mk(
      c(0, 0, 2, 30),
      c(3, 3, 3, 3),
      c(FALSE, FALSE, TRUE, FALSE),
      c(0, 0, 2, 30)
    )
  )
  picked <- whep:::.critn_pick_threshold(resolved, "ara")
  testthat::expect_identical(picked$pre, c(1, 2, 3, 1))
  testthat::expect_identical(picked$cut, c(FALSE, FALSE, TRUE, TRUE))
  testthat::expect_identical(picked$final, c(0, 0, 2, 8))

  # .critn_div maps non-finite divisions to zero.
  testthat::expect_identical(
    whep:::.critn_div(c(0, 1, -1, NA_real_, 6), c(0, 0, 0, 2, 3)),
    c(0, 0, 0, 0, 2)
  )

  # .critn_nh3_emit prevents 0 * Inf = NaN and NA * Inf = NaN.
  testthat::expect_identical(
    whep:::.critn_nh3_emit(c(0, NA_real_, 0.2), c(Inf, Inf, 10)),
    c(0, 0, 2)
  )

  # .critn_rule prioritises yield_potential_cap over non_agricultural_floor.
  testthat::expect_identical(
    whep:::.critn_rule(c(0, 0, 5, NA_real_), c(TRUE, FALSE, FALSE, FALSE)),
    c(
      "yield_potential_cap",
      "non_agricultural_floor",
      "environmental_threshold",
      "environmental_threshold"
    )
  )

  # .critn_ifelse on length-0, mixed scalar/vector, and all-NA conditions.
  testthat::expect_identical(
    whep:::.critn_ifelse(logical(), numeric(), numeric()),
    numeric()
  )
  testthat::expect_identical(
    whep:::.critn_ifelse(c(TRUE, FALSE, NA), 99, c(1, 2, 3)),
    c(99, 2, NA_real_)
  )
  testthat::expect_identical(
    whep:::.critn_ifelse(c(TRUE, FALSE, NA), c(10, 20, 30), 0),
    c(10, 0, NA_real_)
  )
  testthat::expect_identical(
    whep:::.critn_ifelse(c(NA, NA), "y", "n"),
    c(NA_character_, NA_character_)
  )
})

testthat::test_that("missing or unknown biome on agricultural cells aborts rather than fabricating floor", {
  ex <- whep:::.example_critical_n_inputs()
  ref <- whep::calculate_critical_n(inputs = ex)

  for (bad_biome in c(NA_integer_, 0L, 99L)) {
    bad_inp <- ex
    bad_inp$biome[1L] <- bad_biome
    testthat::expect_error(
      whep::calculate_critical_n(inputs = bad_inp),
      class = "whep_critn_unknown_biome"
    )
    testthat::expect_error(
      whep::calculate_critical_n(inputs = bad_inp),
      class = "whep_critn_missing_input"
    )

    # Even bypassing input checks, .critn_env_deposition must not fabricate 0.
    prep_bad <- whep:::.critn_prepare(bad_inp)
    de_bad <- whep:::.critn_env_deposition(prep_bad)
    testthat::expect_true(is.na(de_bad$x_ara[1L]))
    testthat::expect_true(is.na(de_bad$x_igl[1L]))
    testthat::expect_true(all(is.finite(de_bad$x_ara[-1L])))
  }

  # Non-agricultural cells with biome 0 or NA remain accepted and leave valid
  # agricultural cells bit-identical.
  nat_zero <- ex[1L, ]
  nat_zero$cell_id <- 999901L
  nat_zero$area_arable_ha <- 0
  nat_zero$area_intensive_ha <- 0
  nat_zero$biome <- 0L
  nat_na <- nat_zero
  nat_na$cell_id <- 999902L
  nat_na$biome <- NA_integer_
  with_nat <- dplyr::bind_rows(ex, nat_zero, nat_na)
  testthat::expect_identical(whep::calculate_critical_n(inputs = with_nat), ref)
})

testthat::test_that(".critn_pick_threshold and mi handle NA/NaN thresholds consistently", {
  mk <- function(fl, pre, cut, fn) {
    list(floor_ara = fl, pre_ara = pre, cut_ara = cut, final_ara = fn)
  }
  resolved_nan <- list(
    de = mk(
      c(5, 5, 10, NaN, NaN, 5, NaN, NaN, NA_real_, NaN, 10, NA_real_, 10),
      rep(1, 13L),
      rep(FALSE, 13L),
      c(5, 5, 10, NaN, NaN, 5, NaN, NaN, NA_real_, NaN, 10, NA_real_, 10)
    ),
    sw = mk(
      c(NaN, 10, 5, 5, 10, NaN, 5, NaN, NA_real_, Inf, 10, 10, NA_real_),
      rep(2, 13L),
      rep(FALSE, 13L),
      c(NaN, 10, 5, 5, 10, NaN, 5, NaN, NA_real_, Inf, 10, 10, NA_real_)
    ),
    gw = mk(
      c(10, NaN, NaN, 10, 5, NaN, NaN, 5, NA_real_, NaN, NA_real_, 10, 10),
      rep(3, 13L),
      rep(FALSE, 13L),
      c(10, NaN, NaN, 10, 5, NaN, NaN, 5, NA_real_, NaN, NA_real_, 10, 10)
    )
  )
  picked <- whep:::.critn_pick_threshold(resolved_nan, "ara")
  testthat::expect_identical(
    picked$floor,
    c(5, 5, 5, 5, 5, 5, 5, 5, NA_real_, Inf, 10, 10, 10)
  )
  testthat::expect_identical(
    picked$pre,
    c(1, 1, 2, 2, 3, 1, 2, 3, NA_real_, 2, 1, 2, 1)
  )
  testthat::expect_identical(
    picked$cut,
    c(rep(FALSE, 8L), NA, rep(FALSE, 4L))
  )
  testthat::expect_identical(picked$final, picked$floor)

  # End-to-end synthetic cell where sw is NaN (surface-water load insensitive
  # to agricultural N and equal to limit_sw -> 0/0) while de < gw are both
  # finite: mi must pick de, not gw (>2x higher).
  cell <- whep:::.example_critical_n_inputs()[2L, ]
  cell$biome <- 16L
  cell$surface_runoff_ag_kg <- 0
  cell$surface_runoff_natural_kg <- 0
  cell$groundwater_ag_kg <- 0
  cell$groundwater_natural_kg <- 0
  cell$erosion_ag_kg <- 0
  cell$erosion_natural_kg <- 0
  cell$allochthonous_kg <- 0
  cell$aquaculture_kg <- 0
  cell$deposition_water_kg <- 0
  cell$runoff_l <- cell$runoff_l * 20
  cell$wastewater_kg <- cell$runoff_l * 5e-6
  prep <- whep:::.critn_prepare(cell)
  sw_env <- whep:::.critn_env_surface_water(prep)
  de_env <- whep:::.critn_env_deposition(prep)
  gw_env <- whep:::.critn_env_groundwater(prep)
  testthat::expect_true(is.nan(sw_env$x_ara))
  testthat::expect_lt(max(de_env$x_ara, 0), max(gw_env$x_ara, 0))

  out <- whep::calculate_critical_n(inputs = cell) |>
    dplyr::filter(.data$critical_land_use == "ara")
  de_row <- dplyr::filter(out, .data$critical_threshold == "de")
  gw_row <- dplyr::filter(out, .data$critical_threshold == "gw")
  mi_row <- dplyr::filter(out, .data$critical_threshold == "mi")
  testthat::expect_lt(
    de_row$critical_n_input_kgn_ha,
    gw_row$critical_n_input_kgn_ha
  )
  testthat::expect_equal(
    mi_row$critical_n_input_kgn_ha,
    de_row$critical_n_input_kgn_ha
  )
  testthat::expect_identical(mi_row$critical_rule, de_row$critical_rule)
})
