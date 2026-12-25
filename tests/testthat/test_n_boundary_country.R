# Fixtures. Each scenario is a handful of crop rows on the canonical 0.5-degree
# grid (0.25 N row) and a critical surface, run through the real
# build_n_boundary_exceedance(resolution = "grid"), so the country table is
# checked against the grid it is meant to summarise. Expected values are
# derived by hand in each test, in t N. A critical rate of r kg N/ha on 100 ha
# is an allowance of r / 10 t N.

.nbc_lon <- function(cell) {
  c(A = 0.25, B = 0.75, C = 1.25, D = 1.75)[cell]
}

# rows: cell, area_code, item_cbs_code, surplus_n_t, n_input_std_t.
.nbc_surplus <- function(rows) {
  rows |>
    dplyr::mutate(
      lon = unname(.nbc_lon(.data$cell)),
      lat = 0.25,
      year = 2015L,
      area_ha = 100
    ) |>
    dplyr::select(-"cell")
}

# rates: cell, rate (kg N/ha) on a 100 ha source area.
.nbc_critical <- function(rates) {
  rates |>
    dplyr::mutate(
      lon = unname(.nbc_lon(.data$cell)),
      lat = 0.25,
      value = .data$rate,
      source_area_ha = 100,
      image_region = 11L,
      critical_var = "critical_n_surplus",
      critical_land_use = "all",
      critical_threshold = "mi",
      critical_year = 2010L
    ) |>
    dplyr::select(-"cell", -"rate")
}

.nbc_grid <- function(
  surplus,
  critical,
  negative_critical = "keep",
  resolution = "grid"
) {
  whep::build_n_boundary_exceedance(
    surplus = surplus,
    critical = critical,
    land_use = "all",
    resolution = resolution,
    metric = "surplus",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland_split = "none",
    negative_critical = negative_critical
  )
}

.nbc_ag_land <- function(codes = 1:3) {
  tibble::tibble(area_code = as.integer(codes), year = 2015L, area_ha = 1000)
}

# One run: rows and rates in, the country/diagnostics list out.
.nbc_run <- function(
  rows,
  rates,
  negative_critical = "keep",
  ag_land = .nbc_ag_land(),
  ...
) {
  surplus <- .nbc_surplus(rows)
  grid <- .nbc_grid(surplus, .nbc_critical(rates), negative_critical)
  whep::build_n_boundary_country(grid, surplus, ag_land, ...)
}

.nbc_row <- function(x, code) {
  dplyr::filter(x$country, .data$area_code == code)
}

testthat::test_that("a shared border cell is not counted once per polity", {
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          12,           20,
    "A",   2L,         2511L,          8,            10
  )
  rates <- tibble::tribble(~cell, ~rate, "A", 100)
  out <- .nbc_run(rows, rates)
  one <- .nbc_row(out, 1L)
  two <- .nbc_row(out, 2L)

  # The cell surplus is 20 t and its allowance 10 t, so the overshoot is 10 t,
  # shared 12:8 between the polities.
  testthat::expect_equal(one$exceedance_n_t, 6)
  testthat::expect_equal(two$exceedance_n_t, 4)
  testthat::expect_equal(one$positive_surplus_n_t, 12)
  testthat::expect_equal(two$positive_surplus_n_t, 8)
  testthat::expect_equal(one$exceeding_surplus_n_t, 12)
  testthat::expect_equal(two$exceeding_surplus_n_t, 8)
  testthat::expect_equal(c(one$beyond_share, two$beyond_share), c(1, 1))
  # The exceedance over the positive surplus: 6 / 12 and 4 / 8.
  testthat::expect_equal(
    c(
      one$exceedance_share_of_positive_surplus,
      two$exceedance_share_of_positive_surplus
    ),
    c(0.5, 0.5)
  )
  testthat::expect_equal(one$input_std_n_t, 20)
  testthat::expect_equal(two$input_std_n_t, 10)
  testthat::expect_equal(one$excess_share_of_inputs, 6 / 20)
  testthat::expect_equal(two$excess_share_of_inputs, 4 / 10)

  # The world sum is the cell's positive surplus once, from the cell result.
  cell <- .nbc_grid(
    .nbc_surplus(rows),
    .nbc_critical(rates),
    resolution = "cell"
  )
  testthat::expect_equal(cell$cell_actual_n_t, 20)
  testthat::expect_equal(sum(out$country$positive_surplus_n_t), 20)
  testthat::expect_false(
    isTRUE(all.equal(sum(out$country$positive_surplus_n_t), 2 * 20))
  )
  testthat::expect_equal(out$diagnostics$positive_surplus_n_t, 20)
})

testthat::test_that("deficit cells never offset excess in another cell", {
  # Country 1: cell A +10 t against a 4 t allowance (6 t over), cell B -8 t.
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          10,           15,
    "B",   1L,         2511L,          -8,           1
  )
  rates <- tibble::tribble(~cell, ~rate, "A", 40, "B", 50)
  out <- .nbc_run(rows, rates)$country

  # The positive surplus is 10 t, not the net of 2 t.
  testthat::expect_equal(out$positive_surplus_n_t, 10)
  testthat::expect_equal(out$exceeding_surplus_n_t, 10)
  testthat::expect_equal(out$beyond_share, 1)
  testthat::expect_equal(out$boundary_side, "Exceedance")
  testthat::expect_equal(out$exceedance_n_t, 6)
  testthat::expect_equal(out$input_std_n_t, 16)
  testthat::expect_equal(out$excess_share_of_inputs, 6 / 16)

  # Loosen A's allowance to 20 t: nothing exceeds, the positive surplus stays.
  loose <- .nbc_run(rows, tibble::tribble(~cell, ~rate, "A", 200, "B", 50))
  testthat::expect_equal(loose$country$positive_surplus_n_t, 10)
  testthat::expect_equal(loose$country$exceeding_surplus_n_t, 0)
  testthat::expect_equal(loose$country$beyond_share, 0)
  testthat::expect_equal(loose$country$boundary_side, "Within_boundary")
})

testthat::test_that("the beyond-share cut is inclusive and an argument", {
  # Two +10 t cells, one over its 4 t allowance and one under its 20 t one:
  # exactly half of the positive surplus lies in an exceeding cell.
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          10,           12,
    "B",   1L,         2511L,          10,           12
  )
  rates <- tibble::tribble(~cell, ~rate, "A", 40, "B", 200)
  half <- .nbc_run(rows, rates)$country
  testthat::expect_equal(half$beyond_share, 0.5)
  testthat::expect_equal(half$beyond_share_cut, 0.5)
  testthat::expect_equal(half$boundary_side, "Within_boundary")

  low <- .nbc_run(rows, rates, beyond_share_cut = 0.4)$country
  testthat::expect_equal(low$beyond_share_cut, 0.4)
  testthat::expect_equal(low$boundary_side, "Exceedance")
  testthat::expect_equal(low$beyond_share, 0.5)
})

testthat::test_that("negative critical surplus: keep versus clamp", {
  # A +1 t surplus with a -2 t allowance (critical -20 kg N/ha on 100 ha),
  # and 2 t of inputs. Kept, the overshoot is 1 - (-2) = 3 t, more than the
  # inputs; clamped it is 1 t.
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          1,            2
  )
  rates <- tibble::tribble(~cell, ~rate, "A", -20)
  keep <- .nbc_run(rows, rates, "keep")
  clamp <- .nbc_run(rows, rates, "clamp")

  testthat::expect_equal(keep$country$exceedance_n_t, 3)
  testthat::expect_equal(keep$country$excess_share_of_inputs, 1.5)
  testthat::expect_true(keep$country$ratio_outside_unit)
  testthat::expect_equal(keep$diagnostics$excess_share_of_inputs, 1.5)
  testthat::expect_equal(keep$diagnostics$n_ratio_outside_unit, 1L)
  testthat::expect_true(keep$diagnostics$world_ratio_outside_unit)
  testthat::expect_equal(keep$country$negative_critical, "keep")
  # 3 t of exceedance over 1 t of positive surplus.
  testthat::expect_equal(keep$country$exceedance_share_of_positive_surplus, 3)
  testthat::expect_equal(
    keep$diagnostics$exceedance_share_of_positive_surplus,
    3
  )

  testthat::expect_equal(clamp$country$exceedance_n_t, 1)
  testthat::expect_equal(clamp$country$excess_share_of_inputs, 0.5)
  testthat::expect_false(clamp$country$ratio_outside_unit)
  testthat::expect_equal(clamp$diagnostics$excess_share_of_inputs, 0.5)
  testthat::expect_false(clamp$diagnostics$world_ratio_outside_unit)
  testthat::expect_equal(clamp$country$exceedance_share_of_positive_surplus, 1)
  testthat::expect_equal(clamp$country$negative_critical, "clamp")

  # The country's own positive surplus is the same either way.
  for (out in list(keep, clamp)) {
    testthat::expect_equal(out$country$positive_surplus_n_t, 1)
    testthat::expect_equal(out$country$exceeding_surplus_n_t, 1)
    testthat::expect_equal(out$country$beyond_share, 1)
  }
})

testthat::test_that("an exceeding cell with no positive surplus is not counted", {
  # Cell A nets to zero surplus (country 1 +5 t, country 2 -5 t) against a
  # -2 t allowance, so kept it overshoots by 2 t. That overshoot is exceedance
  # (left on a residual row: the crop shares of a zero total are undefined),
  # but the cell is not part of the positive surplus, so country 1's +5 t there
  # must not enter the numerator of its share; counted, the share would be
  # 5 / 4 above one.
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          5,            6,
    "A",   2L,         2511L,          -5,           1,
    "B",   1L,         2511L,          4,            5
  )
  rates <- tibble::tribble(~cell, ~rate, "A", -20, "B", 100)
  out <- .nbc_run(rows, rates, "keep")
  one <- .nbc_row(out, 1L)
  two <- .nbc_row(out, 2L)

  testthat::expect_equal(out$diagnostics$unallocated_exceedance_n_t, 2)
  testthat::expect_equal(out$diagnostics$overshoot_without_surplus_n_t, 2)
  testthat::expect_equal(c(one$exceedance_n_t, two$exceedance_n_t), c(0, 0))
  # Cell B (4 t against 10 t) is the only positive cell and is within.
  testthat::expect_equal(one$positive_surplus_n_t, 4)
  testthat::expect_equal(one$exceeding_surplus_n_t, 0)
  testthat::expect_equal(one$beyond_share, 0)
  testthat::expect_false(one$ratio_outside_unit)
  testthat::expect_equal(two$positive_surplus_n_t, 0)
  testthat::expect_true(is.na(two$beyond_share))
})

testthat::test_that("a country-year without positive surplus is undefined", {
  # Country 3 has one deficit cell. Country 2 has a negative own-crop surplus
  # in a cell that is positive in total (country 1 carries it): its positive
  # surplus is -3 t, also undefined. Both are flagged, listed and counted.
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          8,            9,
    "A",   2L,         2511L,          -3,           1,
    "B",   3L,         2511L,          -4,           1
  )
  rates <- tibble::tribble(~cell, ~rate, "A", 20, "B", 50)
  nourishment <- tibble::tribble(
    ~year, ~area_code, ~nourish,
    2015L, 1L,         "Over",
    2015L, 2L,         "Under",
    2015L, 3L,         "Adequate"
  )
  out <- .nbc_run(rows, rates, nourishment = nourishment)
  three <- .nbc_row(out, 3L)
  two <- .nbc_row(out, 2L)
  one <- .nbc_row(out, 1L)

  testthat::expect_equal(three$positive_surplus_n_t, 0)
  testthat::expect_true(is.na(three$beyond_share))
  testthat::expect_true(is.na(three$exceedance_share_of_positive_surplus))
  testthat::expect_true(is.na(three$boundary_side))
  testthat::expect_true(three$signed_denominator_nonpositive)
  testthat::expect_true(is.na(three$sjos_class))
  # Its inputs are positive, so the headline share is defined (0 / 1).
  testthat::expect_equal(three$excess_share_of_inputs, 0)

  testthat::expect_equal(two$positive_surplus_n_t, -3)
  testthat::expect_true(is.na(two$beyond_share))
  testthat::expect_true(is.na(two$exceedance_share_of_positive_surplus))
  testthat::expect_true(two$signed_denominator_nonpositive)
  # Cell A: 5 t surplus, 2 t allowance, 3 t over, shared -3/5 and 8/5.
  testthat::expect_equal(two$exceedance_n_t, -1.8)
  testthat::expect_true(two$ratio_outside_unit)
  testthat::expect_equal(one$exceedance_n_t, 4.8)
  testthat::expect_equal(one$beyond_share, 1)
  testthat::expect_equal(one$boundary_side, "Exceedance")
  testthat::expect_equal(as.character(one$sjos_class), "Exceedance Over")

  d <- out$diagnostics
  testthat::expect_equal(d$n_undefined_beyond_share, 2L)
  testthat::expect_equal(d$n_undefined_exceedance_share, 2L)
  testthat::expect_equal(d$n_signed_denominator_nonpositive, 2L)
  testthat::expect_equal(d$n_unclassified, 2L)
  testthat::expect_equal(d$n_countries, 3L)
})

testthat::test_that("a signed shared-cell share puts the exceedance ratio outside [0, 1]", {
  # Cell A is shared: country 1 has -3 t and country 2 +8 t, a 5 t unit against
  # a 2 t allowance, so 3 t over, shared -3/5 and 8/5 (-1.8 t and +4.8 t of
  # exceedance). Cell B is country 1 alone: 4 t against 1 t, 3 t over. Country 1
  # therefore has 1.2 t of exceedance over a positive surplus of -3 + 4 = 1 t,
  # a ratio above one, while both of its other ratios stay inside [0, 1]: every
  # unit it is in exceeds, so beyond_share is 1, and its inputs are 6 t.
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          -3,           1,
    "A",   2L,         2511L,          8,            9,
    "B",   1L,         2511L,          4,            5
  )
  rates <- tibble::tribble(~cell, ~rate, "A", 20, "B", 10)
  for (negative_critical in c("keep", "clamp")) {
    out <- .nbc_run(rows, rates, negative_critical)
    one <- .nbc_row(out, 1L)
    two <- .nbc_row(out, 2L)

    testthat::expect_equal(one$exceedance_n_t, 1.2)
    testthat::expect_equal(one$positive_surplus_n_t, 1)
    testthat::expect_equal(one$exceedance_share_of_positive_surplus, 1.2)
    testthat::expect_equal(one$beyond_share, 1)
    testthat::expect_equal(one$excess_share_of_inputs, 1.2 / 6)
    # Only the exceedance ratio is outside [0, 1], and it alone sets the flag.
    testthat::expect_true(one$ratio_outside_unit)

    testthat::expect_equal(two$exceedance_n_t, 4.8)
    testthat::expect_equal(two$exceedance_share_of_positive_surplus, 4.8 / 8)
    testthat::expect_false(two$ratio_outside_unit)

    d <- out$diagnostics
    testthat::expect_equal(d$n_ratio_outside_unit, 1L)
    testthat::expect_equal(d$n_undefined_exceedance_share, 0L)
    # World: 6 t of exceedance over 9 t of positive surplus (the two cells'
    # 5 t and 4 t), inside [0, 1] although one country is not.
    testthat::expect_equal(d$positive_surplus_n_t, 9)
    testthat::expect_equal(d$exceedance_share_of_positive_surplus, 6 / 9)
    testthat::expect_false(d$world_ratio_outside_unit)
  }
})

testthat::test_that("a negative unit beneath a negative allowance is left outside the surpluses", {
  # Cell A: -1 t against a -2 t allowance, kept, so a 1 t overshoot on a unit
  # with a negative surplus; its single crop row has a defined share of one, so
  # the country's exceedance carries the 1 t. Cell B: +4 t well within its
  # allowance. Membership follows the unit's state, not the attributed
  # exceedance: A is outside the positive surplus (4 t, not 3 t) and outside
  # the exceeding surplus (0 t), and its overshoot is reported.
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          -1,           1,
    "B",   1L,         2511L,          4,            5
  )
  rates <- tibble::tribble(~cell, ~rate, "A", -20, "B", 100)
  out <- .nbc_run(rows, rates, "keep")
  one <- .nbc_row(out, 1L)
  d <- out$diagnostics

  testthat::expect_equal(one$exceedance_n_t, 1)
  testthat::expect_equal(one$positive_surplus_n_t, 4)
  testthat::expect_equal(one$exceeding_surplus_n_t, 0)
  testthat::expect_equal(one$beyond_share, 0)
  testthat::expect_equal(one$exceedance_share_of_positive_surplus, 1 / 4)
  testthat::expect_equal(one$boundary_side, "Within_boundary")
  testthat::expect_false(one$ratio_outside_unit)
  testthat::expect_equal(d$overshoot_without_surplus_n_t, 1)
  testthat::expect_equal(d$unallocated_exceedance_n_t, 0)
  testthat::expect_equal(d$n_undefined_attribution_rows, 0L)
  testthat::expect_equal(d$exceedance_gap_n_t, 0, tolerance = 1e-12)

  # Clamped, the allowance is zero and the deficit unit does not overshoot.
  clamp <- .nbc_run(rows, rates, "clamp")
  testthat::expect_equal(clamp$country$exceedance_n_t, 0)
  testthat::expect_equal(clamp$diagnostics$overshoot_without_surplus_n_t, 0)
})

testthat::test_that("the world flag reports a share of inputs above one", {
  # A surplus above the row's inputs, as a balance that includes soil organic
  # matter mineralisation can give: 5 t of surplus on 2 t of inputs with a zero
  # allowance is 5 t of exceedance even after the clamp, 2.5 times the inputs.
  # The exceedance over the positive surplus is exactly one.
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          5,            2
  )
  rates <- tibble::tribble(~cell, ~rate, "A", 0)
  out <- .nbc_run(rows, rates, "clamp")

  testthat::expect_equal(out$country$excess_share_of_inputs, 2.5)
  testthat::expect_equal(out$country$exceedance_share_of_positive_surplus, 1)
  testthat::expect_true(out$country$ratio_outside_unit)
  testthat::expect_equal(out$diagnostics$excess_share_of_inputs, 2.5)
  testthat::expect_true(out$diagnostics$world_ratio_outside_unit)
})

testthat::test_that("the residual reconciles country sums to cell exceedance", {
  # Cell A nets to zero surplus with a -2 t allowance: 2 t of overshoot that
  # no crop share can carry. Cell B is an ordinary exceeding cell.
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          2,            3,
    "A",   1L,         2513L,          -2,           1,
    "B",   1L,         2511L,          6,            7,
    "B",   2L,         2511L,          2,            3
  )
  rates <- tibble::tribble(~cell, ~rate, "A", -20, "B", 50)
  surplus <- .nbc_surplus(rows)
  critical <- .nbc_critical(rates)
  grid <- .nbc_grid(surplus, critical)
  out <- whep::build_n_boundary_country(grid, surplus, .nbc_ag_land())
  d <- out$diagnostics

  # Cell B: 8 t against 5 t, 3 t over, shared 6:2.
  testthat::expect_equal(out$country$exceedance_n_t, c(2.25, 0.75))
  testthat::expect_equal(d$unallocated_exceedance_n_t, 2)
  # The independent path: the cell result, never attributed to crops.
  cell <- .nbc_grid(surplus, critical, resolution = "cell")
  total <- sum(cell$cell_positive_overshoot_n_t, na.rm = TRUE)
  testthat::expect_equal(total, 5)
  testthat::expect_equal(d$cell_exceedance_n_t, total)
  testthat::expect_equal(
    sum(out$country$exceedance_n_t) + d$unallocated_exceedance_n_t,
    total
  )
  testthat::expect_equal(d$exceedance_gap_n_t, 0, tolerance = 1e-12)

  # A grid with its residual rows removed no longer reconciles: refused.
  crops <- dplyr::filter(
    grid,
    .data$attribution_record_type == "crop_allocation"
  )
  testthat::expect_error(
    whep::build_n_boundary_country(crops, surplus, .nbc_ag_land()),
    class = "whep_nbc_unreconciled"
  )
})

testthat::test_that("the world excess share stays in [0, 1] under the clamp", {
  # Random grids with the balance's own sign structure: inputs are
  # non-negative and the surplus is the inputs minus a non-negative removal,
  # so it never exceeds them. The allowance is random and often negative.
  # Cell overshoot <= max(surplus, 0) <= inputs holds once clamped; kept, a
  # negative allowance lifts the overshoot above the surplus (the explicit
  # fixture above pushes it past the inputs).
  shares <- purrr::map(1:40, \(seed) {
    withr::with_seed(seed, {
      n <- 24L
      cells <- sample(-179.75 + 0.5 * (0:59), n)
      rows <- tibble::tibble(
        lon = rep(cells, each = 2L),
        lat = 0.25,
        area_code = sample(1:5, 2L * n, replace = TRUE),
        item_cbs_code = rep(c(2511L, 2513L), times = n),
        year = 2015L,
        area_ha = 100,
        n_input_std_t = stats::runif(2L * n, 0, 100)
      ) |>
        dplyr::mutate(
          surplus_n_t = .data$n_input_std_t * stats::runif(2L * n, -0.5, 1)
        )
      critical <- tibble::tibble(
        lon = cells,
        lat = 0.25,
        value = stats::runif(n, -400, 300),
        source_area_ha = 100,
        image_region = 11L,
        critical_var = "critical_n_surplus",
        critical_land_use = "all",
        critical_threshold = "mi",
        critical_year = 2010L
      )
      ag <- .nbc_ag_land(1:5)
      run <- \(nc) {
        grid <- .nbc_grid(rows, critical, nc)
        whep::build_n_boundary_country(grid, rows, ag)$diagnostics
      }
      list(clamp = run("clamp"), keep = run("keep"))
    })
  })
  clamp <- purrr::map_dbl(shares, \(s) s$clamp$excess_share_of_inputs)
  keep <- purrr::map_dbl(shares, \(s) s$keep$excess_share_of_inputs)
  testthat::expect_true(all(clamp >= 0 & clamp <= 1))
  # The world exceedance over the positive surplus is bounded the same way
  # (a clamped unit overshoot is at most its positive surplus), and the
  # clamped runs are not flagged.
  positive <- purrr::map_dbl(
    shares,
    \(s) s$clamp$exceedance_share_of_positive_surplus
  )
  testthat::expect_true(all(positive >= 0 & positive <= 1))
  testthat::expect_false(any(purrr::map_lgl(
    shares,
    \(s) s$clamp$world_ratio_outside_unit
  )))
  # The property is not vacuous: the shares are well above zero, and kept
  # negative allowances raise the share in every one of these grids.
  testthat::expect_true(all(clamp > 0.05))
  testthat::expect_true(all(keep > clamp))
  gaps <- purrr::map_dbl(shares, \(s) abs(s$clamp$exceedance_gap_n_t))
  testthat::expect_true(all(gaps < 1e-8))
})

testthat::test_that("inputs outside valid cells fall outside both terms", {
  # Cell C has no critical value: its 6 t of inputs are neither in the
  # exceedance nor in the headline denominator, and the valid fraction says so.
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          3,            4,
    "C",   1L,         2511L,          5,            6
  )
  rates <- tibble::tribble(~cell, ~rate, "A", 100)
  out <- .nbc_run(rows, rates)
  testthat::expect_equal(out$country$input_std_n_t, 4)
  testthat::expect_equal(out$country$positive_surplus_n_t, 3)
  testthat::expect_equal(out$diagnostics$input_std_n_t, 4)
  testthat::expect_equal(out$diagnostics$all_input_n_t, 10)
  testthat::expect_equal(out$diagnostics$valid_input_fraction, 0.4)
})

testthat::test_that("the intensive/extensive split compares only valid rows", {
  surplus <- .gs_surplus()
  grid <- suppressMessages(.gs_run("grid", grassland = .gs_grassland()))
  cell <- suppressMessages(.gs_run("cell", grassland = .gs_grassland()))
  ag <- tibble::tibble(area_code = 1:2, year = 2015L, area_ha = 1000)
  out <- whep::build_n_boundary_country(grid, surplus, ag)

  # The headline denominator is the input of the rows the exceedance sums
  # over, formed here from the grid keys independently of the function.
  crops <- dplyr::filter(
    grid,
    .data$attribution_record_type == "crop_allocation"
  )
  keyed <- dplyr::inner_join(
    dplyr::distinct(
      crops,
      .data$lon,
      .data$lat,
      .data$area_code,
      .data$item_cbs_code,
      .data$year
    ),
    surplus,
    by = c("lon", "lat", "area_code", "item_cbs_code", "year")
  )
  expected <- dplyr::summarise(
    keyed,
    input = sum(.data$n_input_std_t),
    .by = "area_code"
  )
  testthat::expect_equal(
    dplyr::arrange(out$country, .data$area_code)$input_std_n_t,
    dplyr::arrange(expected, .data$area_code)$input
  )
  # Some fixture pressure sits in components the comparison leaves out, so
  # the valid fraction is below one.
  testthat::expect_lt(out$diagnostics$valid_input_fraction, 1)
  testthat::expect_equal(
    out$diagnostics$all_input_n_t,
    sum(surplus$n_input_std_t)
  )

  # Positive component surplus, once, from the cell result's own component
  # columns (never attributed to crops); the exceedance reconciles to the
  # summed cell overshoot including the rowless components.
  valid <- dplyr::filter(cell, .data$coverage_state == "valid")
  compared <- c("valid", "empty")
  use_managed <- valid$managed_coverage_state %in% compared
  use_extensive <- valid$extensive_coverage_state %in% compared
  positive <- sum(pmax(valid$managed_actual_n_t[use_managed], 0)) +
    sum(pmax(valid$extensive_actual_n_t[use_extensive], 0))
  testthat::expect_equal(out$diagnostics$positive_surplus_n_t, positive)
  exceeding <- sum(
    valid$managed_actual_n_t[
      use_managed &
        valid$managed_actual_n_t > 0 &
        valid$managed_positive_overshoot_n_t > 0
    ]
  ) +
    sum(
      valid$extensive_actual_n_t[
        use_extensive &
          valid$extensive_actual_n_t > 0 &
          valid$extensive_positive_overshoot_n_t > 0
      ]
    )
  testthat::expect_equal(sum(out$country$exceeding_surplus_n_t), exceeding)
  testthat::expect_equal(
    out$diagnostics$cell_exceedance_n_t,
    sum(valid$cell_positive_overshoot_n_t)
  )
  testthat::expect_equal(
    out$diagnostics$exceedance_gap_n_t,
    0,
    tolerance = 1e-12
  )
  testthat::expect_equal(unique(out$country$grassland_split), "image_density")
})

testthat::test_that("split components never net: managed beside extensive", {
  # Cell B (country 1): cropland is managed (+15 t against a 5 t allowance,
  # 10 t over) and its extensive grassland has a 6 t allowance. The extensive
  # surplus x takes four values; the managed excess is counted in every one.
  b <- dplyr::filter(.gs_surplus(), .data$lon == 0.75)
  ag <- tibble::tibble(area_code = 1L, year = 2015L, area_ha = 1000)
  run <- \(x) {
    surplus <- dplyr::mutate(
      b,
      surplus_n_t = dplyr::if_else(.data$item_cbs_code == 3000L, x, 15),
      n_input_std_t = pmax(.data$surplus_n_t, 0) + 1
    )
    grid <- suppressMessages(whep::build_n_boundary_exceedance(
      surplus = surplus,
      critical = .gs_critical(),
      land_use = "all",
      resolution = "grid",
      actual_year = 2015L,
      critical_reference_year = 2010L,
      grassland = .gs_grassland()
    ))
    list(
      country = whep::build_n_boundary_country(grid, surplus, ag),
      grid = grid
    )
  }
  # x = -8: the cell nets to +7 t, but the country's positive surplus is the
  # managed 15 t, not the 7 t a cell-level rule would take.
  net <- run(-8)
  testthat::expect_equal(unique(net$grid$cell_actual_n_t), 7)
  testthat::expect_equal(net$country$country$positive_surplus_n_t, 15)
  testthat::expect_equal(net$country$country$exceeding_surplus_n_t, 15)
  testthat::expect_equal(net$country$country$exceedance_n_t, 10)
  testthat::expect_equal(net$country$country$beyond_share, 1)

  # x = -30: the cell nets to -15 t and a cell-level rule would see no
  # positive surplus at all; the managed excess still counts.
  deficit <- run(-30)
  testthat::expect_equal(unique(deficit$grid$cell_actual_n_t), -15)
  testthat::expect_equal(deficit$country$country$positive_surplus_n_t, 15)
  testthat::expect_equal(deficit$country$country$exceeding_surplus_n_t, 15)
  testthat::expect_equal(deficit$country$country$exceedance_n_t, 10)
  testthat::expect_equal(deficit$country$diagnostics$exceedance_gap_n_t, 0)

  # x = +2: extensive headroom of 4 t; a positive surplus that does not exceed.
  under <- run(2)$country$country
  testthat::expect_equal(under$positive_surplus_n_t, 17)
  testthat::expect_equal(under$exceeding_surplus_n_t, 15)
  testthat::expect_equal(under$beyond_share, 15 / 17)

  # x = +9: 3 t over the extensive allowance, so both components exceed.
  over <- run(9)$country$country
  testthat::expect_equal(over$positive_surplus_n_t, 24)
  testthat::expect_equal(over$exceeding_surplus_n_t, 24)
  testthat::expect_equal(over$exceedance_n_t, 13)
})

testthat::test_that("undefined attribution keeps a unit's rows in the shares", {
  # Cell A: country 1 +5 t and country 2 -5 t sum to zero, so the crop shares
  # are undefined and the overshoot sits on a residual record; kept negative
  # allowance (-2 t) here. Cell B: countries 1 and 2 share a +6 t surplus
  # against a 2 t allowance. Membership follows the unit's state, not the
  # attributed exceedance, so cell B's rows count and cell A's do not (zero
  # surplus), and the diagnostics count the residual unit and the two rows.
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          5,            6,
    "A",   2L,         2511L,          -5,           1,
    "B",   1L,         2511L,          4,            5,
    "B",   2L,         2511L,          2,            3
  )
  rates <- tibble::tribble(~cell, ~rate, "A", -20, "B", 20)
  keep <- .nbc_run(rows, rates, "keep")
  clamp <- .nbc_run(rows, rates, "clamp")

  d <- keep$diagnostics
  testthat::expect_equal(d$n_undefined_attribution_rows, 2L)
  testthat::expect_equal(d$n_unallocated_units, 1L)
  testthat::expect_equal(d$unallocated_exceedance_n_t, 2)
  # Kept, cell A overshoots by 2 t with a zero surplus: outside both shares.
  testthat::expect_equal(d$overshoot_without_surplus_n_t, 2)
  testthat::expect_equal(keep$country$positive_surplus_n_t, c(4, 2))
  testthat::expect_equal(keep$country$exceeding_surplus_n_t, c(4, 2))
  testthat::expect_equal(keep$country$beyond_share, c(1, 1))

  # Clamped, cell A has a zero allowance and a zero surplus: no overshoot, so
  # every exceeding unit has a positive surplus and nothing is left outside.
  testthat::expect_equal(clamp$diagnostics$overshoot_without_surplus_n_t, 0)
  testthat::expect_equal(clamp$diagnostics$n_unallocated_units, 0L)
  testthat::expect_equal(clamp$diagnostics$n_undefined_attribution_rows, 2L)
  testthat::expect_equal(clamp$country$exceeding_surplus_n_t, c(4, 2))
})

testthat::test_that("an ill-conditioned unit still counts in the shares", {
  # Country 1 +1 t and country 2 -(1 - 1e-12) t: the unit surplus is 1e-12 t,
  # positive but far below the rounding-safe fraction of the 2 t moved, so no
  # crop share is defined and the 1e-12 t overshoot (zero allowance) goes to a
  # residual record. Country 1's rows are still in a positive, exceeding unit,
  # so its share is one although its attributed exceedance is zero.
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          1,            2,
    "A",   2L,         2511L,          -1 + 1e-12,   1
  )
  rates <- tibble::tribble(~cell, ~rate, "A", 0)
  out <- .nbc_run(rows, rates, "clamp")
  one <- .nbc_row(out, 1L)
  testthat::expect_equal(one$exceedance_n_t, 0)
  testthat::expect_equal(one$positive_surplus_n_t, 1)
  testthat::expect_equal(one$exceeding_surplus_n_t, 1)
  testthat::expect_equal(one$beyond_share, 1)
  testthat::expect_equal(one$boundary_side, "Exceedance")
  testthat::expect_equal(out$diagnostics$n_undefined_attribution_rows, 2L)
  testthat::expect_equal(out$diagnostics$n_unallocated_units, 1L)
  testthat::expect_equal(
    out$diagnostics$unallocated_exceedance_n_t,
    1e-12,
    tolerance = 1e-3
  )
})

testthat::test_that("the agricultural area is summed per country-year", {
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          3,            4,
    "B",   2L,         2511L,          3,            4
  )
  rates <- tibble::tribble(~cell, ~rate, "A", 100, "B", 100)
  ag <- tibble::tribble(
    ~area_code, ~year, ~area_ha,
    1L,         2015L, 40,
    1L,         2015L, 60,
    1L,         2016L, 999
  )
  out <- .nbc_run(rows, rates, ag_land = ag)
  testthat::expect_equal(.nbc_row(out, 1L)$ag_area_ha, 100)
  # A country-year with no land row is NA, not zero.
  testthat::expect_true(is.na(.nbc_row(out, 2L)$ag_area_ha))
  testthat::expect_equal(out$diagnostics$n_missing_ag_area, 1L)
  testthat::expect_error(
    .nbc_run(rows, rates, ag_land = dplyr::mutate(ag, area_code = 9L)),
    class = "whep_nbc_no_ag_land"
  )
  testthat::expect_error(
    .nbc_run(rows, rates, ag_land = dplyr::mutate(ag, area_ha = 0)),
    class = "whep_absent_input"
  )
})

testthat::test_that("the classification uses the levels of sjos_levels", {
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          10,           12,
    "B",   2L,         2511L,          10,           12
  )
  rates <- tibble::tribble(~cell, ~rate, "A", 40, "B", 200)
  nourishment <- tibble::tribble(
    ~year, ~area_code, ~nourish,
    2015L, 1L,         "Adequate",
    2015L, 2L,         "Over"
  )
  out <- .nbc_run(rows, rates, nourishment = nourishment)$country
  testthat::expect_s3_class(out$sjos_class, "factor")
  testthat::expect_equal(levels(out$sjos_class), whep::sjos_levels$level)
  testthat::expect_equal(
    as.character(out$sjos_class),
    c("Exceedance Adequate", "Within_boundary Over")
  )
  # The labels are the ones classify_sjos_n() gives its per-crop side.
  crop <- whep::classify_sjos_n(
    whep::build_n_boundary_exceedance(
      .nbc_surplus(rows),
      .nbc_critical(rates),
      land_use = "all",
      resolution = "country",
      actual_year = 2015L,
      critical_reference_year = 2010L,
      grassland_split = "none"
    ),
    nourishment
  )
  testthat::expect_equal(
    dplyr::arrange(crop, .data$area_code)$boundary_side,
    out$boundary_side
  )
  testthat::expect_false(rlang::has_name(
    .nbc_run(rows, rates)$country,
    "sjos_class"
  ))
})

testthat::test_that("the country table refuses inputs it cannot read faithfully", {
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          3,            4
  )
  rates <- tibble::tribble(~cell, ~rate, "A", 100)
  surplus <- .nbc_surplus(rows)
  critical <- .nbc_critical(rates)
  grid <- .nbc_grid(surplus, critical)
  ag <- .nbc_ag_land()

  # A cell result has no crop rows.
  testthat::expect_error(
    whep::build_n_boundary_country(
      .nbc_grid(surplus, critical, resolution = "cell"),
      surplus,
      ag
    ),
    "Missing columns"
  )
  # A surplus that is not the one the grid came from.
  testthat::expect_error(
    whep::build_n_boundary_country(
      grid,
      dplyr::mutate(surplus, area_code = 7L),
      ag
    ),
    class = "whep_nbc_missing_input"
  )
  testthat::expect_error(
    whep::build_n_boundary_country(
      grid,
      dplyr::bind_rows(surplus, surplus),
      ag
    ),
    class = "whep_nbc_duplicate_surplus"
  )
  # An input-mode grid, and a grid of mixed clamp settings.
  testthat::expect_error(
    whep::build_n_boundary_country(
      dplyr::mutate(grid, metric = "input"),
      surplus,
      ag
    ),
    class = "whep_nbc_metric"
  )
  mixed <- dplyr::bind_rows(
    grid,
    dplyr::mutate(grid, negative_critical = "clamp")
  )
  testthat::expect_error(
    whep::build_n_boundary_country(mixed, surplus, ag),
    class = "whep_nbc_mixed_runs"
  )
  testthat::expect_error(
    whep::build_n_boundary_country(grid, surplus, ag, beyond_share_cut = 1),
    "beyond_share_cut"
  )
  testthat::expect_error(
    whep::build_n_boundary_country(
      grid,
      surplus,
      ag,
      nourishment = tibble::tibble(
        year = 2015L,
        area_code = 1L,
        nourish = c("Under", "Over")
      )
    ),
    class = "whep_nbc_duplicate_nourishment"
  )
})

testthat::test_that("the country table example runs and is coherent", {
  out <- whep::build_n_boundary_country(example = TRUE)
  testthat::expect_named(out, c("country", "diagnostics"))
  # Ordered by polity_code: AFG-1919-2025 then ARM-1991-2025.
  testthat::expect_equal(
    out$country$polity_code,
    c("AFG-1919-2025", "ARM-1991-2025")
  )
  testthat::expect_equal(
    out$country$boundary_side,
    c("Within_boundary", "Exceedance")
  )
  testthat::expect_equal(out$country$exceedance_n_t, c(4, 6))
  testthat::expect_equal(out$diagnostics$exceedance_gap_n_t, 0)
})

# build_nitrogen_balance() splits each grid row into a rainfed and an
# irrigated part (whep#1233), so calculate_n_surplus() returns two rows per
# cell, crop and year. build_n_boundary_exceedance() sums them back to one
# before comparing a cell with its critical surplus; the country table must
# read the surplus the same way, or it would refuse the default balance.
.nbc_split_regimes <- function(surplus, irrigated_share = 0.3) {
  additive <- c("surplus_n_t", "n_input_std_t", "area_ha")
  dplyr::bind_rows(
    surplus |>
      dplyr::mutate(
        water_regime = "rainfed",
        dplyr::across(dplyr::all_of(additive), \(v) v * (1 - irrigated_share))
      ),
    surplus |>
      dplyr::mutate(
        water_regime = "irrigated",
        dplyr::across(dplyr::all_of(additive), \(v) v * irrigated_share)
      )
  )
}

testthat::test_that("a rainfed/irrigated split surplus gives the unsplit table", {
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",            1L,          2511L,           10,             20,
    "B",            1L,          2511L,           -8,              5,
    "C",            2L,          2513L,            6,             12
  )
  critical <- .nbc_critical(tibble::tribble(
    ~cell, ~rate,
    "A",      20,
    "B",      20,
    "C",      20
  ))
  unsplit <- .nbc_surplus(rows)
  split <- .nbc_split_regimes(unsplit)
  expected <- whep::build_n_boundary_country(
    .nbc_grid(unsplit, critical),
    unsplit,
    .nbc_ag_land()
  )
  out <- whep::build_n_boundary_country(
    .nbc_grid(split, critical),
    split,
    .nbc_ag_land()
  )
  testthat::expect_equal(out$country, expected$country)
  testthat::expect_equal(out$diagnostics, expected$diagnostics)
  testthat::expect_equal(sum(out$country$input_std_n_t), 37)
})

testthat::test_that("a duplicate within one water regime is still refused", {
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",            1L,          2511L,           10,             20
  )
  critical <- .nbc_critical(tibble::tribble(~cell, ~rate, "A", 20))
  split <- .nbc_split_regimes(.nbc_surplus(rows))
  doubled <- dplyr::bind_rows(
    split,
    dplyr::filter(split, .data$water_regime == "rainfed")
  )
  testthat::expect_error(
    whep::build_n_boundary_country(
      .nbc_grid(split, critical),
      doubled,
      .nbc_ag_land(1L)
    ),
    class = "whep_nbc_duplicate_surplus"
  )
})

testthat::test_that("n_boundary_exceedance and n_boundary_country run natively on polity_code", {
  rows <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          10,           15,
    "B",   1L,         2513L,          6,            10,
    "B",   2L,         2511L,          4,            8
  )
  rates <- tibble::tribble(~cell, ~rate, "A", 40, "B", 50)
  surplus_area <- .nbc_surplus(rows)
  critical <- .nbc_critical(rates)
  ag_area <- .nbc_ag_land(1:2)
  nourish_area <- tibble::tribble(
    ~year, ~area_code, ~nourish,
    2015L, 1L,         "Adequate",
    2015L, 2L,         "Over"
  )
  grid_area <- .nbc_grid(surplus_area, critical)
  pol_exc_area <- .nbc_grid(surplus_area, critical, resolution = "polity")
  ctry_area <- whep::build_n_boundary_country(
    grid_area,
    surplus_area,
    ag_area,
    nourishment = nourish_area
  )

  # Convert every territorial input to pure polity_code (zero area_code column)
  code_map <- c("1" = "ARM-1991-2025", "2" = "AFG-1919-2025")
  to_polity <- function(df) {
    df |>
      dplyr::mutate(
        polity_code = unname(code_map[as.character(.data$area_code)])
      ) |>
      dplyr::select(-"area_code")
  }
  surplus_pol <- to_polity(surplus_area)
  ag_pol <- to_polity(ag_area)
  nourish_pol <- to_polity(nourish_area)
  testthat::expect_false("area_code" %in% names(surplus_pol))

  grid_pol <- .nbc_grid(surplus_pol, critical)
  pol_exc_pol <- .nbc_grid(surplus_pol, critical, resolution = "polity")
  ctry_pol <- whep::build_n_boundary_country(
    grid_pol,
    surplus_pol,
    ag_pol,
    nourishment = nourish_pol
  )

  testthat::expect_true("polity_code" %in% names(grid_pol))
  testthat::expect_false("area_code" %in% names(grid_pol))
  testthat::expect_true("polity_code" %in% names(pol_exc_pol))
  testthat::expect_false("area_code" %in% names(pol_exc_pol))
  testthat::expect_true("polity_code" %in% names(ctry_pol$country))
  testthat::expect_false("area_code" %in% names(ctry_pol$country))

  # Conservation invariant: zero reconciliation gap to cell exceedance
  testthat::expect_equal(
    ctry_pol$diagnostics$exceedance_gap_n_t,
    0,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(ctry_pol$country$exceedance_n_t),
    sum(pol_exc_pol$exceedance_n_t),
    tolerance = 1e-12
  )

  # Exact numeric parity with area_code-keyed runs
  num_cols <- c(
    "exceedance_n_t",
    "input_std_n_t",
    "excess_share_of_inputs",
    "positive_surplus_n_t",
    "exceeding_surplus_n_t",
    "beyond_share",
    "ag_area_ha"
  )
  area_cmp <- ctry_area$country |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::arrange(.data$year, .data$polity_code)
  pol_cmp <- dplyr::arrange(ctry_pol$country, .data$year, .data$polity_code)
  testthat::expect_equal(
    pol_cmp[num_cols],
    area_cmp[num_cols],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    as.character(pol_cmp$sjos_class),
    as.character(area_cmp$sjos_class)
  )
})

testthat::test_that("build_n_boundary_country handles separate regime on polity_code", {
  surplus_area <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_cbs_code, ~year, ~water_regime,
    ~area_ha, ~surplus_n_t, ~n_input_std_t,
    0.25, 0.25, 1L,         2511L,          2015L, "rainfed",
    50,       0.25,         1.25,
    0.25, 0.25, 1L,         2511L,          2015L, "irrigated",
    30,       6.5,          7.5,
    0.25, 0.25, 2L,         2513L,          2015L, "rainfed",
    20,       0.25,         1.25
  )
  critical <- tibble::tibble(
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
  ag_area <- tibble::tibble(
    area_code = c(1L, 2L),
    year = 2015L,
    area_ha = c(80, 20)
  )
  code_map <- c("1" = "ARM-1991-2025", "2" = "AFG-1919-2025")
  surplus_pol <- surplus_area |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
  ag_pol <- ag_area |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")

  grid_area <- whep::build_n_boundary_exceedance(
    surplus = surplus_area,
    critical = critical,
    land_use = "ara",
    resolution = "grid",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    regime_comparison = "separate"
  )
  grid_pol <- whep::build_n_boundary_exceedance(
    surplus = surplus_pol,
    critical = critical,
    land_use = "ara",
    resolution = "grid",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    regime_comparison = "separate"
  )
  out_area <- whep::build_n_boundary_country(grid_area, surplus_area, ag_area)
  out_pol <- whep::build_n_boundary_country(grid_pol, surplus_pol, ag_pol)

  testthat::expect_true("polity_code" %in% names(out_pol$country))
  testthat::expect_false("area_code" %in% names(out_pol$country))
  testthat::expect_equal(out_pol$diagnostics$exceedance_gap_n_t, 0)
  cmp_area <- out_area$country |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::arrange(.data$year, .data$polity_code)
  cmp_pol <- dplyr::arrange(out_pol$country, .data$year, .data$polity_code)
  testthat::expect_equal(
    cmp_pol[c("exceedance_n_t", "input_std_n_t", "positive_surplus_n_t")],
    cmp_area[c("exceedance_n_t", "input_std_n_t", "positive_surplus_n_t")]
  )
})

testthat::test_that("build_n_boundary_country collapses regimes accurately and rejects intra-regime duplicates", {
  surplus <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~water_regime,
    ~area_ha, ~surplus_n_t, ~n_input_std_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2015L, "rainfed",
    50,       2.0,          4.0,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2015L, "irrigated",
    30,       6.0,          8.0,
    0.25, 0.25, "AFG-1919-2025", 3000L,          2015L, "rainfed",
    20,       1.0,          3.0
  )
  critical <- tibble::tibble(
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
  ag_land <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    year = 2015L,
    area_ha = c(80, 20)
  )
  grid_net <- whep::build_n_boundary_exceedance(
    surplus = surplus,
    critical = critical,
    land_use = "ara",
    resolution = "grid",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    regime_comparison = "netted"
  )
  surplus_orig <- data.table::copy(surplus)
  res <- whep::build_n_boundary_country(grid_net, surplus, ag_land)
  testthat::expect_identical(surplus, surplus_orig)
  testthat::expect_equal(res$diagnostics$exceedance_gap_n_t, 0)
  # Only ara crop (2511) counts in all_input_n_t, excluding grass 3000.
  testthat::expect_equal(res$diagnostics$all_input_n_t, 12)
  testthat::expect_equal(res$country$input_std_n_t, 12)
  testthat::expect_null(attr(res$country, ".internal.selfref"))
  testthat::expect_null(attr(res$diagnostics, ".internal.selfref"))

  # Duplicate row within the same regime aborts loudly instead of summing away.
  dup_surplus <- dplyr::bind_rows(surplus, surplus[1L, ])
  testthat::expect_error(
    whep::build_n_boundary_country(grid_net, dup_surplus, ag_land),
    class = "whep_nbc_duplicate_surplus"
  )
})

# ---- Deep invariant & mechanical bug regression suite -----------------------

.nbc_pol_fixture <- function(
  negative_critical = "clamp",
  land_use = "all"
) {
  surplus <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~surplus_n_t, ~n_input_std_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2015L, 60,       12,           20,
    0.25, 0.25, "AFG-1919-2025", 2511L,          2015L, 40,       8,            10,
    0.75, 0.25, "ARM-1991-2025", 2511L,          2015L, 100,      -4,           6
  )
  critical <- tibble::tribble(
    ~lon, ~lat, ~value, ~source_area_ha, ~image_region,
    0.25, 0.25, 100,    100,             11L,
    0.75, 0.25, 100,    100,             11L
  ) |>
    dplyr::mutate(
      critical_var = "critical_n_surplus",
      critical_land_use = land_use,
      critical_threshold = "mi",
      critical_year = 2010L
    )
  grid <- whep::build_n_boundary_exceedance(
    surplus = surplus,
    critical = critical,
    land_use = land_use,
    resolution = "grid",
    metric = "surplus",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland_split = "none",
    negative_critical = negative_critical
  )
  ag_land <- tibble::tibble(
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    year = 2015L,
    area_ha = c(160, 40)
  )
  nourishment <- tibble::tibble(
    year = 2015L,
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    nourish = c("Adequate", "Over")
  )
  list(
    grid = grid,
    surplus = surplus,
    ag_land = ag_land,
    nourishment = nourishment
  )
}

testthat::test_that("restricted provenance is carried onto country and diagnostics from every input", {
  f <- .nbc_pol_fixture()
  pub <- whep::build_n_boundary_country(
    f$grid,
    f$surplus,
    f$ag_land,
    f$nourishment
  )
  testthat::expect_equal(whep::whep_data_access(pub$country), "unknown")
  testthat::expect_equal(whep::whep_data_access(pub$diagnostics), "unknown")

  mark_tbl <- \(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  mark_col <- \(df) dplyr::mutate(df, data_access = "restricted")

  cases <- list(
    ex_tbl = whep::build_n_boundary_country(
      mark_tbl(f$grid),
      f$surplus,
      f$ag_land,
      f$nourishment
    ),
    su_tbl = whep::build_n_boundary_country(
      f$grid,
      mark_tbl(f$surplus),
      f$ag_land
    ),
    ag_tbl = whep::build_n_boundary_country(
      f$grid,
      f$surplus,
      mark_tbl(f$ag_land)
    ),
    no_tbl = whep::build_n_boundary_country(
      f$grid,
      f$surplus,
      f$ag_land,
      mark_tbl(f$nourishment)
    ),
    su_col = whep::build_n_boundary_country(
      f$grid,
      mark_col(f$surplus),
      f$ag_land
    ),
    ex_dt = whep::build_n_boundary_country(
      whep::whep_carry_access(data.table::as.data.table(mark_col(f$grid))),
      f$surplus,
      f$ag_land
    )
  )
  for (nm in names(cases)) {
    res <- cases[[nm]]
    testthat::expect_equal(
      whep::whep_data_access(res$country),
      "restricted",
      info = nm
    )
    testthat::expect_equal(
      whep::whep_data_access(res$diagnostics),
      "restricted",
      info = nm
    )
    testthat::expect_s3_class(res$country, "whep_restricted_tbl")
    testthat::expect_s3_class(res$diagnostics, "whep_restricted_tbl")
  }

  # Legacy area_code path also carries restricted provenance across exit.
  rows_leg <- tibble::tribble(
    ~cell, ~area_code, ~item_cbs_code, ~surplus_n_t, ~n_input_std_t,
    "A",   1L,         2511L,          12,           20
  )
  su_leg <- .nbc_surplus(rows_leg)
  gr_leg <- .nbc_grid(
    su_leg,
    .nbc_critical(tibble::tribble(~cell, ~rate, "A", 100))
  )
  leg_res <- whep::build_n_boundary_country(
    mark_tbl(gr_leg),
    su_leg,
    .nbc_ag_land(1L)
  )
  testthat::expect_equal(whep::whep_data_access(leg_res$country), "restricted")
  testthat::expect_equal(
    whep::whep_data_access(leg_res$diagnostics),
    "restricted"
  )
})

testthat::test_that("data.table inputs run with parity, never mutate callers, and leak no selfref", {
  f <- .nbc_pol_fixture()
  ref <- whep::build_n_boundary_country(
    f$grid,
    f$surplus,
    f$ag_land,
    f$nourishment
  )

  ex_dt <- data.table::as.data.table(f$grid)
  su_dt <- data.table::as.data.table(f$surplus)
  ag_dt <- data.table::as.data.table(f$ag_land)
  no_dt <- data.table::as.data.table(f$nourishment)
  ex_orig <- data.table::copy(ex_dt)
  su_orig <- data.table::copy(su_dt)
  ag_orig <- data.table::copy(ag_dt)
  no_orig <- data.table::copy(no_dt)

  out <- whep::build_n_boundary_country(ex_dt, su_dt, ag_dt, no_dt)
  testthat::expect_identical(out$country, ref$country)
  testthat::expect_identical(out$diagnostics, ref$diagnostics)
  testthat::expect_identical(ex_dt, ex_orig)
  testthat::expect_identical(su_dt, su_orig)
  testthat::expect_identical(ag_dt, ag_orig)
  testthat::expect_identical(no_dt, no_orig)
  testthat::expect_false(data.table::is.data.table(out$country))
  testthat::expect_false(data.table::is.data.table(out$diagnostics))
  testthat::expect_null(attr(out$country, ".internal.selfref"))
  testthat::expect_null(attr(out$diagnostics, ".internal.selfref"))

  # Also test regime-split surplus passed as data.table.
  su_sp <- .nbc_split_regimes(f$surplus)
  su_sp_dt <- data.table::as.data.table(su_sp)
  su_sp_orig <- data.table::copy(su_sp_dt)
  out_sp <- whep::build_n_boundary_country(ex_dt, su_sp_dt, ag_dt, no_dt)
  testthat::expect_equal(out_sp$country, ref$country)
  testthat::expect_equal(out_sp$diagnostics, ref$diagnostics)
  testthat::expect_identical(su_sp_dt, su_sp_orig)
  testthat::expect_null(attr(out_sp$country, ".internal.selfref"))
  testthat::expect_null(attr(out_sp$diagnostics, ".internal.selfref"))
})

testthat::test_that("non-data.frame inputs abort cleanly without base-R crashes", {
  f <- .nbc_pol_fixture()
  su_reg <- dplyr::mutate(f$surplus, water_regime = "rainfed")

  testthat::expect_error(
    whep::build_n_boundary_country(1:3, su_reg, f$ag_land),
    class = "whep_nbc_invalid_input"
  )
  testthat::expect_error(
    whep::build_n_boundary_country(NULL, f$surplus, f$ag_land),
    class = "whep_nbc_invalid_input"
  )
  testthat::expect_error(
    whep::build_n_boundary_country(f$grid, 1:3, f$ag_land),
    class = "whep_nbc_invalid_input"
  )
  testthat::expect_error(
    whep::build_n_boundary_country(f$grid, f$surplus, 1:3),
    class = "whep_nbc_invalid_input"
  )
  testthat::expect_error(
    whep::build_n_boundary_country(
      f$grid,
      f$surplus,
      f$ag_land,
      nourishment = list(
        year = 2015L,
        polity_code = "ARM-1991-2025",
        nourish = "Over"
      )
    ),
    class = "whep_nbc_invalid_input"
  )
})

testthat::test_that("0-row exceedance aborts as no-crop-rows and mixed runs emit direct class", {
  f <- .nbc_pol_fixture()

  testthat::expect_error(
    whep::build_n_boundary_country(f$grid[0L, ], f$surplus, f$ag_land),
    class = "whep_nbc_no_crop_rows"
  )

  mixed <- dplyr::bind_rows(
    f$grid,
    dplyr::mutate(f$grid, negative_critical = "keep")
  )
  caught <- tryCatch(
    {
      whep::build_n_boundary_country(mixed, f$surplus, f$ag_land)
      "none"
    },
    whep_nbc_mixed_runs = function(e) "direct",
    error = function(e) paste(class(e), collapse = ",")
  )
  testthat::expect_identical(caught, "direct")
})

testthat::test_that("NA or invalid metric and run stamps abort cleanly", {
  f <- .nbc_pol_fixture()

  g_na_metric <- f$grid
  g_na_metric$metric[[1L]] <- NA_character_
  testthat::expect_error(
    whep::build_n_boundary_country(g_na_metric, f$surplus, f$ag_land),
    class = "whep_nbc_metric"
  )

  for (col in c(
    "negative_critical",
    "land_use",
    "grassland_split",
    "regime_comparison"
  )) {
    g_bad <- f$grid
    g_bad[[col]] <- NA_character_
    testthat::expect_error(
      whep::build_n_boundary_country(g_bad, f$surplus, f$ag_land),
      class = "whep_nbc_invalid_stamp"
    )
  }

  g_bogus_lu <- dplyr::mutate(f$grid, land_use = "bogus")
  testthat::expect_error(
    whep::build_n_boundary_country(g_bogus_lu, f$surplus, f$ag_land),
    class = "whep_nbc_invalid_stamp"
  )
})

testthat::test_that("reconciliation rejects NA/NaN gaps and Inf cell exceedance", {
  f <- .nbc_pol_fixture()

  # All rows of one country carry NA exceedance -> NA gap must abort cleanly.
  g_na <- f$grid
  g_na$exceedance_n_t[g_na$polity_code == "AFG-1919-2025"] <- NA_real_
  testthat::expect_error(
    whep::build_n_boundary_country(g_na, f$surplus, f$ag_land),
    class = "whep_nbc_unreconciled"
  )

  # Inf cell_positive_overshoot_n_t on a valid residual cell must not bypass
  # Inf > Inf == FALSE inside .nbc_assert_reconciled().
  g_inf_res <- dplyr::bind_rows(
    f$grid,
    dplyr::mutate(
      f$grid[1L, ],
      cell_id = 999999L,
      polity_code = NA_character_,
      item_cbs_code = NA_integer_,
      cell_positive_overshoot_n_t = Inf,
      unallocated_positive_overshoot_n_t = 0,
      attribution_record_type = "cell_residual"
    )
  )
  testthat::expect_error(
    whep::build_n_boundary_country(g_inf_res, f$surplus, f$ag_land),
    class = "whep_nbc_unreconciled"
  )

  # Inf exceedance_n_t against finite cell overshoot gives -Inf gap.
  g_inf_exc <- f$grid
  g_inf_exc$exceedance_n_t[[1L]] <- Inf
  testthat::expect_error(
    whep::build_n_boundary_country(g_inf_exc, f$surplus, f$ag_land),
    class = "whep_nbc_unreconciled"
  )

  # Direct guard check on NA, NaN, and Inf gaps in .nbc_assert_reconciled().
  for (bad_tbl in list(
    tibble::tibble(
      year = 2015L,
      cell_exceedance_n_t = 10,
      exceedance_gap_n_t = NA_real_
    ),
    tibble::tibble(
      year = 2015L,
      cell_exceedance_n_t = Inf,
      exceedance_gap_n_t = NaN
    ),
    tibble::tibble(
      year = 2015L,
      cell_exceedance_n_t = Inf,
      exceedance_gap_n_t = Inf
    )
  )) {
    testthat::expect_error(
      whep:::.nbc_assert_reconciled(bad_tbl),
      class = "whep_nbc_unreconciled"
    )
  }

  # Inf cell_positive_overshoot_n_t on crop rows is rejected at crop boundary.
  g_inf_crop <- f$grid
  g_inf_crop$cell_positive_overshoot_n_t[1:2] <- Inf
  testthat::expect_error(
    whep::build_n_boundary_country(g_inf_crop, f$surplus, f$ag_land),
    class = "whep_nbc_nonfinite_input"
  )
})

testthat::test_that("non-finite inputs and areas abort instead of producing bogus shares", {
  f <- .nbc_pol_fixture()

  su_inf <- f$surplus
  su_inf$n_input_std_t[[1L]] <- Inf
  testthat::expect_error(
    whep::build_n_boundary_country(f$grid, su_inf, f$ag_land),
    class = "whep_nbc_nonfinite_input"
  )

  su_ninf <- f$surplus
  su_ninf$n_input_std_t[[1L]] <- -Inf
  testthat::expect_error(
    whep::build_n_boundary_country(f$grid, su_ninf, f$ag_land),
    class = "whep_nbc_nonfinite_input"
  )

  # Non-finite input in an unmatched cell in the run's year still corrupts
  # all_input_n_t and valid_input_fraction.
  su_extra_inf <- dplyr::bind_rows(
    f$surplus,
    tibble::tibble(
      lon = 5.25,
      lat = 0.25,
      polity_code = "ARM-1991-2025",
      item_cbs_code = 2511L,
      year = 2015L,
      area_ha = 10,
      surplus_n_t = 5,
      n_input_std_t = Inf
    )
  )
  testthat::expect_error(
    whep::build_n_boundary_country(f$grid, su_extra_inf, f$ag_land),
    class = "whep_nbc_nonfinite_input"
  )

  ag_inf <- f$ag_land
  ag_inf$area_ha[[1L]] <- Inf
  testthat::expect_error(
    whep::build_n_boundary_country(f$grid, f$surplus, ag_inf),
    class = "whep_nbc_nonfinite_input"
  )

  g_inf_act <- f$grid
  g_inf_act$actual_n_t[[3L]] <- Inf
  g_inf_act$cell_actual_n_t[[3L]] <- Inf
  testthat::expect_error(
    whep::build_n_boundary_country(g_inf_act, f$surplus, f$ag_land),
    class = "whep_nbc_nonfinite_input"
  )
})

testthat::test_that("NA flag columns do not poison diagnostic counts to NA", {
  f <- .nbc_pol_fixture()

  g_stat <- f$grid
  g_stat$attribution_status[[1L]] <- NA_character_
  out_stat <- whep::build_n_boundary_country(g_stat, f$surplus, f$ag_land)
  testthat::expect_identical(
    out_stat$diagnostics$n_undefined_attribution_rows,
    1L
  )

  g_rec <- f$grid
  g_rec$cell_positive_overshoot_n_t[1:2] <- 11
  g_rec <- dplyr::bind_rows(
    g_rec,
    dplyr::mutate(
      g_rec[1L, ],
      attribution_record_type = NA_character_,
      unallocated_positive_overshoot_n_t = 1
    )
  )
  out_rec <- whep::build_n_boundary_country(g_rec, f$surplus, f$ag_land)
  testthat::expect_identical(out_rec$diagnostics$n_unallocated_units, 0L)

  g_act <- f$grid
  g_act$actual_n_t[[1L]] <- NA_real_
  out_act <- whep::build_n_boundary_country(g_act, f$surplus, f$ag_land)
  testthat::expect_false(anyNA(out_act$country$signed_denominator_nonpositive))
  testthat::expect_identical(
    out_act$diagnostics$n_signed_denominator_nonpositive,
    0L
  )
})

testthat::test_that("duplicate crop rows in exceedance are refused even on within-boundary cells", {
  surplus <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~surplus_n_t, ~n_input_std_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2015L, 100,      5,            10
  )
  critical <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    value = 100,
    source_area_ha = 100,
    image_region = 11L,
    critical_var = "critical_n_surplus",
    critical_land_use = "all",
    critical_threshold = "mi",
    critical_year = 2010L
  )
  grid <- whep::build_n_boundary_exceedance(
    surplus = surplus,
    critical = critical,
    land_use = "all",
    resolution = "grid",
    metric = "surplus",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland_split = "none"
  )
  ag <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    year = 2015L,
    area_ha = 100
  )
  testthat::expect_error(
    whep::build_n_boundary_country(dplyr::bind_rows(grid, grid), surplus, ag),
    class = "whep_nbc_duplicate_exceedance"
  )

  # Same guard under regime_comparison = "separate".
  su_sep <- .nbc_split_regimes(surplus)
  grid_sep <- whep::build_n_boundary_exceedance(
    surplus = su_sep,
    critical = critical,
    land_use = "all",
    resolution = "grid",
    metric = "surplus",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland_split = "none",
    regime_comparison = "separate"
  )
  testthat::expect_error(
    whep::build_n_boundary_country(
      dplyr::bind_rows(grid_sep, grid_sep[1L, ]),
      su_sep,
      ag
    ),
    class = "whep_nbc_duplicate_exceedance"
  )
})

testthat::test_that("NA keys never match NA keys in surplus or regime joins", {
  f <- .nbc_pol_fixture()

  g_yr <- f$grid
  g_yr$year[[3L]] <- NA_integer_
  su_yr <- f$surplus
  su_yr$year[[3L]] <- NA_integer_
  ag_yr <- dplyr::bind_rows(
    f$ag_land,
    tibble::tibble(
      polity_code = "ARM-1991-2025",
      year = NA_integer_,
      area_ha = 50
    )
  )
  testthat::expect_error(
    whep::build_n_boundary_country(g_yr, su_yr, ag_yr),
    class = "whep_nbc_missing_input"
  )

  g_lon <- f$grid
  g_lon$lon[[3L]] <- NA_real_
  su_lon <- f$surplus
  su_lon$lon[[3L]] <- NA_real_
  testthat::expect_error(
    whep::build_n_boundary_country(g_lon, su_lon, f$ag_land),
    class = "whep_nbc_missing_input"
  )

  # Separate regime mode: NA water_regime must never match NA water_regime.
  su_sep <- .nbc_split_regimes(f$surplus[1L, ])
  cr_sep <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    value = 100,
    source_area_ha = 100,
    image_region = 11L,
    critical_var = "critical_n_surplus",
    critical_land_use = "ara",
    critical_threshold = "mi",
    critical_year = 2010L
  )
  g_sep <- whep::build_n_boundary_exceedance(
    su_sep,
    cr_sep,
    land_use = "ara",
    resolution = "grid",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland_split = "none",
    regime_comparison = "separate"
  )
  g_sep$water_regime[[1L]] <- NA_character_
  su_sep$water_regime[[1L]] <- NA_character_
  testthat::expect_error(
    whep::build_n_boundary_country(g_sep, su_sep, f$ag_land),
    class = "whep_nbc_missing_input"
  )
})

testthat::test_that("regime collapse ignores duplicate NA-crop rows and unrelated years", {
  f <- .nbc_pol_fixture()
  ref <- whep::build_n_boundary_country(f$grid, f$surplus, f$ag_land)
  su_sp <- .nbc_split_regimes(f$surplus)

  su_na_crops <- dplyr::bind_rows(
    su_sp,
    tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~surplus_n_t, ~n_input_std_t, ~water_regime,
      0.25, 0.25, "ARM-1991-2025", NA_integer_,    2015L, 1,        1,            1,              "rainfed",
      0.25, 0.25, "ARM-1991-2025", NA_integer_,    2015L, 2,        2,            2,              "rainfed"
    )
  )
  out_na <- whep::build_n_boundary_country(f$grid, su_na_crops, f$ag_land)
  testthat::expect_equal(out_na$country, ref$country)
  testthat::expect_equal(out_na$diagnostics, ref$diagnostics)

  su_other_yr <- dplyr::bind_rows(
    su_sp,
    dplyr::mutate(su_sp[1L, ], year = 2010L),
    dplyr::mutate(su_sp[1L, ], year = 2010L)
  )
  out_yr <- whep::build_n_boundary_country(f$grid, su_other_yr, f$ag_land)
  testthat::expect_equal(out_yr$country, ref$country)
  testthat::expect_equal(out_yr$diagnostics, ref$diagnostics)
})

testthat::test_that("32-bit integer columns do not overflow or crash grouped sums", {
  f <- .nbc_pol_fixture()

  # Overflowing group (ARM: 2e9 + 2e9) beside non-overflowing group (AFG: 10L).
  su_big <- f$surplus
  su_big$n_input_std_t <- c(2000000000L, 10L, 2000000000L)
  out_big <- testthat::expect_no_warning(
    whep::build_n_boundary_country(f$grid, su_big, f$ag_land)
  )
  testthat::expect_equal(
    out_big$country$input_std_n_t,
    c(10, 4000000000)
  )
  testthat::expect_equal(out_big$diagnostics$all_input_n_t, 4000000010)

  # Same overflow across rainfed + irrigated regime collapse without warning.
  su_reg_big <- dplyr::bind_rows(
    dplyr::mutate(
      f$surplus,
      water_regime = "rainfed",
      n_input_std_t = c(2000000000L, 5L, 3L)
    ),
    dplyr::mutate(
      f$surplus,
      water_regime = "irrigated",
      n_input_std_t = c(2000000000L, 5L, 3L)
    )
  )
  out_reg <- testthat::expect_no_warning(
    whep::build_n_boundary_country(f$grid, su_reg_big, f$ag_land)
  )
  testthat::expect_equal(
    out_reg$country$input_std_n_t,
    c(10, 4000000006)
  )

  # Multi-year integer cell_positive_overshoot_n_t overflow in one year only.
  su2 <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~surplus_n_t, ~n_input_std_t,
    0.25, 0.25, "ARM-1991-2025", 2511L,          2015L, 100,      12,           20,
    0.75, 0.25, "ARM-1991-2025", 2511L,          2015L, 100,      12,           20
  )
  cr2 <- tibble::tribble(
    ~lon, ~lat, ~value, ~source_area_ha, ~image_region,
    0.25, 0.25, 100,    100,             11L,
    0.75, 0.25, 100,    100,             11L
  ) |>
    dplyr::mutate(
      critical_var = "critical_n_surplus",
      critical_land_use = "all",
      critical_threshold = "mi",
      critical_year = 2010L
    )
  g15 <- whep::build_n_boundary_exceedance(
    su2,
    cr2,
    land_use = "all",
    resolution = "grid",
    metric = "surplus",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland_split = "none"
  )
  g2 <- dplyr::bind_rows(g15, dplyr::mutate(g15[1L, ], year = 2016L))
  g2$cell_positive_overshoot_n_t <- c(2000000000L, 2000000000L, 2L)
  g2$exceedance_n_t <- c(2000000000L, 2000000000L, 2L)
  su_2yr <- dplyr::bind_rows(su2, dplyr::mutate(su2[1L, ], year = 2016L))
  ag_2yr <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    year = c(2015L, 2016L),
    area_ha = c(2000000000L, 100L)
  )
  out_2yr <- testthat::expect_no_warning(
    whep::build_n_boundary_country(g2, su_2yr, ag_2yr)
  )
  testthat::expect_equal(
    out_2yr$diagnostics$cell_exceedance_n_t,
    c(4000000000, 2)
  )
  testthat::expect_equal(out_2yr$diagnostics$exceedance_gap_n_t, c(0, 0))
})

testthat::test_that("unit resolution handles logical-NA branches and rejects unknown components", {
  f <- .nbc_pol_fixture()

  g_log <- f$grid
  g_log$boundary_component <- c("managed", "managed", "extensive")
  g_log$managed_actual_n_t <- g_log$cell_actual_n_t
  g_log$extensive_actual_n_t <- g_log$cell_actual_n_t
  g_log$managed_positive_overshoot_n_t <- g_log$cell_positive_overshoot_n_t
  g_log$extensive_positive_overshoot_n_t <- g_log$cell_positive_overshoot_n_t
  g_log$regime_actual_n_t <- NA
  g_log$regime_positive_overshoot_n_t <- NA
  out_log <- whep::build_n_boundary_country(g_log, f$surplus, f$ag_land)
  testthat::expect_equal(out_log$diagnostics$exceedance_gap_n_t, 0)

  g_unk <- g_log
  g_unk$boundary_component[[3L]] <- "igl_unrated"
  testthat::expect_error(
    whep::build_n_boundary_country(g_unk, f$surplus, f$ag_land),
    class = "whep_nbc_invalid_component"
  )
})

testthat::test_that("row-order permutation invariance, schema, and combined split/separate invariants hold", {
  testthat::skip_if_not_installed("pointblank")

  f <- .nbc_pol_fixture()
  ref <- whep::build_n_boundary_country(
    f$grid,
    f$surplus,
    f$ag_land,
    f$nourishment
  )

  # Permuting input rows in all four tables yields bit-exact identical results.
  rev_idx <- \(df) df[rev(seq_len(nrow(df))), , drop = FALSE]
  perm <- whep::build_n_boundary_country(
    rev_idx(f$grid),
    rev_idx(f$surplus),
    rev_idx(f$ag_land),
    rev_idx(f$nourishment)
  )
  testthat::expect_identical(perm$country, ref$country)
  testthat::expect_identical(perm$diagnostics, ref$diagnostics)

  # Pointblank schema and domain invariants on country & diagnostics.
  pointblank::expect_col_exists(
    ref$country,
    c(
      "year",
      "polity_code",
      "exceedance_n_t",
      "input_std_n_t",
      "excess_share_of_inputs",
      "positive_surplus_n_t",
      "exceeding_surplus_n_t",
      "beyond_share",
      "exceedance_share_of_positive_surplus",
      "boundary_side",
      "ag_area_ha",
      "signed_denominator_nonpositive",
      "ratio_outside_unit",
      "nourish",
      "sjos_class"
    )
  )
  pointblank::expect_col_vals_not_null(
    ref$country,
    c(
      "year",
      "polity_code",
      "signed_denominator_nonpositive",
      "ratio_outside_unit"
    )
  )
  pointblank::expect_col_vals_in_set(
    ref$country,
    "boundary_side",
    c("Exceedance", "Within_boundary", NA_character_)
  )
  pointblank::expect_col_vals_between(
    ref$diagnostics,
    "valid_input_fraction",
    left = 0,
    right = 1
  )
  pointblank::expect_col_vals_equal(
    ref$diagnostics,
    "exceedance_gap_n_t",
    0
  )

  # Boundary beyond_share_cut values: 0 is valid; non-finite/out-of-range abort.
  cut0 <- whep::build_n_boundary_country(
    f$grid,
    f$surplus,
    f$ag_land,
    beyond_share_cut = 0
  )
  testthat::expect_equal(cut0$country$beyond_share_cut, c(0, 0))
  for (bad_cut in list(
    -0.01,
    1,
    NA_real_,
    NaN,
    Inf,
    -Inf,
    "0.5",
    c(0.2, 0.5)
  )) {
    testthat::expect_error(
      whep::build_n_boundary_country(
        f$grid,
        f$surplus,
        f$ag_land,
        beyond_share_cut = bad_cut
      ),
      "beyond_share_cut"
    )
  }

  # 0-row nourishment keeps all rows unclassified cleanly.
  no0 <- whep::build_n_boundary_country(
    f$grid,
    f$surplus,
    f$ag_land,
    f$nourishment[0L, ]
  )
  testthat::expect_true(all(is.na(no0$country$nourish)))
  testthat::expect_true(all(is.na(no0$country$sjos_class)))
  testthat::expect_identical(no0$diagnostics$n_unclassified, 2L)

  # Combined grassland_split = "image_density" + regime_comparison = "separate"
  # conserves cell exceedance exactly.
  gs_su <- .nbc_split_regimes(.gs_surplus(), irrigated_share = 0.4)
  gs_grid <- suppressMessages(whep::build_n_boundary_exceedance(
    surplus = gs_su,
    critical = .gs_critical(),
    land_use = "all",
    resolution = "grid",
    actual_year = 2015L,
    critical_reference_year = 2010L,
    grassland = .gs_grassland(),
    regime_comparison = "separate"
  ))
  gs_ag <- tibble::tibble(area_code = 1:2, year = 2015L, area_ha = 1000)
  gs_out <- whep::build_n_boundary_country(gs_grid, gs_su, gs_ag)
  testthat::expect_equal(
    gs_out$diagnostics$exceedance_gap_n_t,
    0,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    unique(gs_out$country$grassland_split),
    "image_density"
  )
  testthat::expect_identical(
    unique(gs_out$country$regime_comparison),
    "separate"
  )
  testthat::expect_equal(
    sum(gs_out$country$exceedance_n_t) +
      gs_out$diagnostics$unallocated_exceedance_n_t,
    gs_out$diagnostics$cell_exceedance_n_t,
    tolerance = 1e-12
  )
})
