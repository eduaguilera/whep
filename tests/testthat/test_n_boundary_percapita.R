# One year with a world population of 6e9 (three countries summing to 6e9), so
# the world per-capita bounds are low_pc = 60e9 / 6e9 = 10 and
# high_pc = 125e9 / 6e9 kg N/cap/yr. Three n_percapita values exercise the
# below-bound, in-band and above-cap branches of the piecewise normalization.
.low_pc <- 60e9 / 6e9
.high_pc <- 125e9 / 6e9

.npc_fixture <- function() {
  tibble::tribble(
    ~year, ~area_code, ~n_percapita_kg,
    2000L, 10L, 5, # below low_pc (10)
    2000L, 20L, 15, # in band (10 .. 20.83)
    2000L, 30L, 500 # far above high_pc -> hits the cap of 6
  )
}

.nourish_fixture <- function() {
  tibble::tribble(
    ~year, ~area_code, ~value_norm, ~population,
    2000L, 10L, 0.8, 3e9,
    2000L, 20L, 1.5, 2e9,
    2000L, 30L, 2.4, 1e9
  )
}

testthat::test_that("below-bound N normalizes to n/low_pc times afs_share", {
  out <- whep::build_n_boundary_percapita(.npc_fixture(), .nourish_fixture())
  a10 <- dplyr::filter(out, area_code == 10L)
  testthat::expect_equal(a10$boundary_norm, (5 / .low_pc) * 0.8)
})

testthat::test_that("in-band N maps linearly onto the [1, 2] band", {
  out <- whep::build_n_boundary_percapita(.npc_fixture(), .nourish_fixture())
  a20 <- dplyr::filter(out, area_code == 20L)
  expected <- (1 + (15 - .low_pc) / (.high_pc - .low_pc)) * 0.8
  testthat::expect_equal(a20$boundary_norm, expected)
  testthat::expect_gt(a20$boundary_norm / 0.8, 1)
  testthat::expect_lt(a20$boundary_norm / 0.8, 2)
})

testthat::test_that("far-above-bound N is capped at 6 before afs_share", {
  out <- whep::build_n_boundary_percapita(.npc_fixture(), .nourish_fixture())
  a30 <- dplyr::filter(out, area_code == 30L)
  # 1 + 500 / high_pc = 25 > 6, so the pre-share norm is capped at 6.
  testthat::expect_equal(a30$boundary_norm, 6 * 0.8)
})

testthat::test_that("the upper per-capita boundary is capped at 40 kg", {
  population <- tibble::tibble(
    year = 2000L,
    area_code = 10L,
    population = 1e9
  )
  bounds <- whep:::.n_boundary_world_bounds(
    population,
    whep::n_boundary_params
  )
  testthat::expect_equal(bounds$high_pc, 40)
})

testthat::test_that("complete population sets the world denominator", {
  full_pop <- dplyr::bind_rows(
    dplyr::select(.nourish_fixture(), year, area_code, population),
    tibble::tibble(year = 2000L, area_code = 99L, population = 4e9)
  )
  fallback <- whep::build_n_boundary_percapita(
    .npc_fixture(),
    .nourish_fixture(),
    afs_share = 1
  )
  complete <- whep::build_n_boundary_percapita(
    .npc_fixture(),
    .nourish_fixture(),
    population = full_pop,
    afs_share = 1
  )
  testthat::expect_false(
    isTRUE(all.equal(fallback$boundary_norm, complete$boundary_norm))
  )
})

testthat::test_that("afs_share scales the boundary norm linearly", {
  full <- whep::build_n_boundary_percapita(
    .npc_fixture(),
    .nourish_fixture(),
    afs_share = 1.0
  )
  scaled <- whep::build_n_boundary_percapita(
    .npc_fixture(),
    .nourish_fixture(),
    afs_share = 0.8
  )
  full <- dplyr::arrange(full, area_code)
  scaled <- dplyr::arrange(scaled, area_code)
  testthat::expect_equal(scaled$boundary_norm, full$boundary_norm * 0.8)
})

testthat::test_that("the join yields both scatter axes and population", {
  out <- whep::build_n_boundary_percapita(.npc_fixture(), .nourish_fixture())
  testthat::expect_named(
    out,
    c("year", "area_code", "nourish_norm", "boundary_norm", "population")
  )
  a20 <- dplyr::filter(out, area_code == 20L)
  # nourish_norm is passed through from the nourishment value_norm.
  testthat::expect_equal(a20$nourish_norm, 1.5)
  testthat::expect_equal(a20$population, 2e9)
})

testthat::test_that("a country absent from nourishment drops out of the scatter", {
  npc <- dplyr::bind_rows(
    .npc_fixture(),
    tibble::tibble(year = 2000L, area_code = 99L, n_percapita_kg = 12)
  )
  out <- whep::build_n_boundary_percapita(npc, .nourish_fixture())
  testthat::expect_false(99L %in% out$area_code)
})

testthat::test_that("build_n_boundary_percapita aborts on a missing column", {
  testthat::expect_error(
    whep::build_n_boundary_percapita(
      dplyr::rename(.npc_fixture(), n_kg = n_percapita_kg),
      .nourish_fixture()
    ),
    "n_percapita_kg"
  )
})

testthat::test_that("build_n_boundary_percapita runs natively on polity_code with exact parity", {
  npc_area <- tibble::tribble(
    ~year, ~area_code, ~n_percapita_kg,
    2000L, 10L, 5,
    2000L, 20L, 15,
    2000L, 203L, 500
  )
  nour_area <- tibble::tribble(
    ~year, ~area_code, ~value_norm, ~population,
    2000L, 10L, 0.8, 3e9,
    2000L, 20L, 1.5, 2e9,
    2000L, 203L, 2.4, 1e9
  )
  pop_area <- dplyr::bind_rows(
    dplyr::select(nour_area, "year", "area_code", "population"),
    tibble::tibble(year = 2000L, area_code = 99L, population = 4e9)
  )
  code_map <- c(
    "10" = "AUS-1901-2025",
    "20" = "BWA-1966-2025",
    "203" = "ESP-1800-2025",
    "99" = "ISL-1800-2025"
  )
  to_pol <- function(df) {
    df |>
      dplyr::mutate(
        polity_code = unname(code_map[as.character(.data$area_code)])
      ) |>
      dplyr::select(-"area_code")
  }

  out_legacy <- whep::build_n_boundary_percapita(
    npc_area,
    nour_area,
    population = pop_area
  )
  out_pol <- whep::build_n_boundary_percapita(
    to_pol(npc_area),
    to_pol(nour_area),
    population = to_pol(pop_area)
  )

  testthat::expect_named(
    out_pol,
    c("year", "polity_code", "nourish_norm", "boundary_norm", "population")
  )
  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_equal(
    out_pol$polity_code,
    unname(code_map[as.character(out_legacy$area_code)])
  )
  testthat::expect_equal(
    out_pol[c("nourish_norm", "boundary_norm", "population")],
    out_legacy[c("nourish_norm", "boundary_norm", "population")],
    tolerance = 1e-12
  )

  # Missing territorial key aborts cleanly
  testthat::expect_error(
    whep::build_n_boundary_percapita(
      dplyr::select(to_pol(npc_area), -"polity_code"),
      to_pol(nour_area)
    ),
    class = "whep_missing_polity_key"
  )
})
