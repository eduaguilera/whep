# Tests for R/admin_shares_seam.R (plan T28, the seam back-cast core).
#
# Fixtures: `helper_level1_grid.R` (T37) for the main path and
# `helper_seam_1890.R` for the reduction and seam-agnosticism proofs
# T29 reuses.

# --- shared fixture builders --------------------------------------------------

# Country A's granted-depth compartments only. B is level 0 and carries no
# `level_polity_code`, so it is not a unit of this back-cast.
seam_grid_a <- function() {
  dplyr::filter(.level1_country_grid(), level == 1L)
}

# The T37 cropland with cell 1 halved and cell 4 doubled in 1974, so A1
# and A2 move in opposite directions and a common factor cannot cancel in
# the renormalisation.
seam_tilted_cropland <- function() {
  .level1_gridded_cropland() |>
    dplyr::mutate(
      cropland_ha = dplyr::case_when(
        year == 1974L & lon == 10.25 & lat == 40.25 ~ cropland_ha * 0.5,
        year == 1974L & lon == 11.75 & lat == 40.25 ~ cropland_ha * 2,
        .default = cropland_ha
      )
    )
}

seam_extent_a <- function(cropland = seam_tilted_cropland()) {
  whep::aggregate_unit_extent(cropland, seam_grid_a(), "cropland_ha")
}

# A minimal shares table: one container, one item, the binding indicator.
seam_shares <- function(units, years, share, area_code = 920L) {
  tibble::tibble(
    area_code = as.integer(area_code),
    level = 1L,
    item_prod_code = 15L,
    indicator_used = "area_harvested",
    level_polity_code = units,
    year = as.integer(years),
    share = share,
    treatment_year = "observed"
  )
}

# A minimal extent table in `aggregate_unit_extent()`'s output shape.
seam_extent <- function(units, years, extent_ha, area_code = 920L) {
  tibble::tibble(
    area_code = as.integer(area_code),
    level_polity_code = units,
    level = 1L,
    year = as.integer(years),
    extent_ha = extent_ha,
    extent_basis = "cropland_ha"
  )
}

seam_count <- function(out, name) {
  out$counters$n[out$counters$diagnostic == name]
}

seam_share_at <- function(out, unit, yr) {
  out$shares |>
    dplyr::filter(level_polity_code == unit, year == yr) |>
    dplyr::pull(share)
}

# --- aggregate_unit_extent ----------------------------------------------------

test_that("the unit extent is the compartment-weighted cell sum", {
  extent <- seam_extent_a(.level1_gridded_cropland())

  # A1 holds cell 1 (1000 ha) and cell 3 (800) whole and 0.3 of cell 2
  # (1200); A2 holds 0.5 of cell 2, cell 4 (900) and cell 6 (700).
  a1 <- extent |>
    dplyr::filter(level_polity_code == "A-A1-1900-2100", year == 1975L)
  a2 <- extent |>
    dplyr::filter(level_polity_code == "A-A2-1975-2100", year == 1975L)

  expect_equal(a1$extent_ha, 1000 + 0.3 * 1200 + 800)
  expect_equal(a2$extent_ha, 0.5 * 1200 + 900 + 700)
  expect_equal(unique(extent$extent_basis), "cropland_ha")
  expect_named(
    extent,
    c(
      "area_code",
      "level_polity_code",
      "level",
      "year",
      "extent_ha",
      "extent_basis"
    )
  )
})

test_that("t0 geometry is held fixed: an edge starting later still counts", {
  # A2's containment edge starts in 1975 (`.level1_country_grid()`), and
  # the extent is still computed for 1974 -- the plan's t0-geometry
  # convention, which is what lets a 1974 back-cast row exist for A2.
  extent <- seam_extent_a(.level1_gridded_cropland())
  a2_1974 <- extent |>
    dplyr::filter(level_polity_code == "A-A2-1975-2100", year == 1974L)

  expect_equal(nrow(a2_1974), 1L)
  expect_gt(a2_1974$extent_ha, 0)
})

test_that("the livestock proxy classes are expressible as quantities", {
  grid <- seam_grid_a()
  pasture <- .level1_gridded_pasture()

  # `pasture` class: pasture_ha + rangeland_ha (spatialize_livestock.R).
  ext_pasture <- whep::aggregate_unit_extent(
    pasture,
    grid,
    c("pasture_ha", "rangeland_ha")
  )
  a1 <- ext_pasture |>
    dplyr::filter(level_polity_code == "A-A1-1900-2100", year == 1975L)
  expect_equal(a1$extent_ha, (200 + 100) + 0.3 * (150 + 250) + (100 + 50))
  expect_equal(unique(ext_pasture$extent_basis), "pasture_ha+rangeland_ha")

  # `rangeland` class: rangeland_ha alone.
  ext_range <- whep::aggregate_unit_extent(pasture, grid, "rangeland_ha")
  expect_equal(
    ext_range |>
      dplyr::filter(level_polity_code == "A-A1-1900-2100", year == 1975L) |>
      dplyr::pull(extent_ha),
    100 + 0.3 * 250 + 50
  )
})

test_that("a weighted lookup expresses the mixed class and per-item bases", {
  grid <- seam_grid_a()
  wide <- dplyr::left_join(
    .level1_gridded_pasture(),
    .level1_gridded_cropland(),
    by = c("lon", "lat", "year")
  )
  lookup <- tibble::tribble(
    ~species_group, ~quantity,      ~weight,
    "pigs",         "cropland_ha",  1,
    "other",        "pasture_ha",   0.5,
    "other",        "rangeland_ha", 0.5,
    "other",        "cropland_ha",  0.5
  )

  extent <- whep::aggregate_unit_extent(
    wide,
    grid,
    lookup,
    extent_by = "species_group"
  )
  mixed <- extent |>
    dplyr::filter(
      species_group == "other",
      level_polity_code == "A-A1-1900-2100",
      year == 1975L
    )
  # 0.5 * (pasture + rangeland) + 0.5 * cropland, per compartment.
  expect_equal(
    mixed$extent_ha,
    0.5 *
      ((200 + 100) + 0.3 * (150 + 250) + (100 + 50)) +
      0.5 * (1000 + 0.3 * 1200 + 800)
  )
  expect_equal(
    mixed$extent_basis,
    "0.5*cropland_ha+0.5*pasture_ha+0.5*rangeland_ha"
  )
  expect_equal(
    extent |>
      dplyr::filter(species_group == "pigs") |>
      dplyr::pull(extent_basis) |>
      unique(),
    "cropland_ha"
  )
})

test_that("a gridded key column becomes an extent key", {
  typed <- tidyr::crossing(
    .level1_gridded_cropland(),
    luh2_type = c("c3ann", "c4ann")
  ) |>
    dplyr::mutate(
      type_ha = dplyr::if_else(luh2_type == "c3ann", 0.75, 0.25) * cropland_ha
    ) |>
    dplyr::select(lon, lat, year, luh2_type, type_ha)

  extent <- whep::aggregate_unit_extent(
    typed,
    seam_grid_a(),
    "type_ha",
    extent_by = "luh2_type"
  )
  expect_true("luh2_type" %in% names(extent))
  expect_equal(
    extent |>
      dplyr::filter(
        luh2_type == "c3ann",
        level_polity_code == "A-A1-1900-2100",
        year == 1975L
      ) |>
      dplyr::pull(extent_ha),
    0.75 * (1000 + 0.3 * 1200 + 800)
  )
})

test_that("the residual unit is the container minus its units", {
  extent <- whep::aggregate_unit_extent(
    .level1_gridded_cropland(),
    seam_grid_a(),
    "cropland_ha",
    container_frac = .level1_level0_shares(),
    residual_code = "A-RESIDUAL"
  )
  year <- dplyr::filter(extent, year == 1975L)
  residual <- dplyr::filter(year, level_polity_code == "A-RESIDUAL")
  units <- dplyr::filter(year, level_polity_code != "A-RESIDUAL")

  # Container A holds cells 1, 3, 4, 6 whole and 0.8 of cell 2.
  container <- 1000 + 800 + 900 + 700 + 0.8 * 1200
  expect_equal(residual$extent_ha, container - sum(units$extent_ha))
  expect_equal(residual$level, 1L)
})

test_that("a residual without container fractions aborts", {
  expect_error(
    whep::aggregate_unit_extent(
      .level1_gridded_cropland(),
      seam_grid_a(),
      "cropland_ha",
      residual_code = "A-RESIDUAL"
    ),
    "container_frac"
  )
})

test_that("a residual code that names a real unit aborts", {
  expect_error(
    whep::aggregate_unit_extent(
      .level1_gridded_cropland(),
      seam_grid_a(),
      "cropland_ha",
      container_frac = .level1_level0_shares(),
      residual_code = "A-A1-1900-2100"
    ),
    "already a unit"
  )
})

test_that("duplicate compartments and missing quantities abort", {
  doubled <- dplyr::bind_rows(seam_grid_a(), seam_grid_a()[1, ])
  expect_error(
    whep::aggregate_unit_extent(
      .level1_gridded_cropland(),
      doubled,
      "cropland_ha"
    ),
    "more than"
  )

  holed <- .level1_gridded_cropland()
  holed$cropland_ha[1] <- NA_real_
  expect_error(
    whep::aggregate_unit_extent(holed, seam_grid_a(), "cropland_ha"),
    "missing value"
  )
})

test_that("an unknown quantity column aborts naming it", {
  expect_error(
    whep::aggregate_unit_extent(
      .level1_gridded_cropland(),
      seam_grid_a(),
      "grassland_ha"
    ),
    "grassland_ha"
  )
})

# --- check_extent_jumps -------------------------------------------------------

test_that("an isolated extent collapse is flagged, extent_basis aside", {
  extent <- seam_extent(
    rep("Z1", 4),
    1900:1903,
    c(1000, 1010, 5, 1020)
  )
  flags <- whep::check_extent_jumps(extent)

  expect_equal(flags$year, c(1902L, 1903L))
  expect_false("extent_basis" %in% names(flags))
  expect_true(all(
    c("area_code", "level_polity_code", "level") %in%
      names(
        flags
      )
  ))
})

test_that("a smooth extent is not flagged", {
  extent <- seam_extent(rep("Z1", 4), 1900:1903, c(1000, 1010, 1020, 1030))
  expect_equal(nrow(whep::check_extent_jumps(extent)), 0L)
})

# --- backcast_admin_shares: the main path -------------------------------------

test_that("an empty back-cast window is a no-op on the observed rows", {
  # t0 resolves to 1974, the extent's first year, so there is nothing
  # before the seam. Every observed row must survive untouched.
  shares <- .level1_admin_shares()
  out <- whep::backcast_admin_shares(shares, seam_extent_a())

  observed <- dplyr::filter(out$shares, treatment == "observed")
  expect_equal(nrow(observed), nrow(shares))
  expect_equal(
    dplyr::arrange(observed, year, item_prod_code, level_polity_code)$share,
    dplyr::arrange(shares, year, item_prod_code, level_polity_code)$share
  )
  expect_equal(seam_count(out, "seam_supersedes_observed"), 0L)
  expect_false(any(out$shares$treatment %in% "backcast_t0_geometry"))
})

test_that("the T37 fixture back-casts 1974 on t0 = 1975 geometry", {
  shares <- .level1_admin_shares()
  extent <- seam_extent_a()
  seam <- tibble::tibble(
    area_code = 900L,
    item_prod_code = c(15L, 44L),
    t0 = 1975L
  )
  out <- whep::backcast_admin_shares(shares, extent, seam = seam)

  back <- out$shares |>
    dplyr::filter(year == 1974L, item_prod_code == 15L) |>
    dplyr::arrange(level_polity_code)

  # A2's edge starts in 1975, so its 1974 row exists only because the
  # unit set and the geometry are both held at t0.
  expect_equal(
    back$level_polity_code,
    c("A-A1-1900-2100", "A-A2-1975-2100")
  )
  expect_equal(back$treatment, rep("backcast_t0_geometry", 2))
  expect_true(all(is.na(back$value)))
  expect_true(all(is.na(back$treatment_year)))

  # The plan's formula, written out: s_u(t0) * E_u(t) / E_u(t0),
  # renormalised over the t0 unit set.
  e <- function(unit, yr) {
    extent$extent_ha[extent$level_polity_code == unit & extent$year == yr]
  }
  s0 <- c(650 / 1100, 450 / 1100)
  tilde <- c(
    s0[1] * e("A-A1-1900-2100", 1974L) / e("A-A1-1900-2100", 1975L),
    s0[2] * e("A-A2-1975-2100", 1974L) / e("A-A2-1975-2100", 1975L)
  )
  expect_equal(back$share, tilde / sum(tilde), tolerance = 1e-12)
  expect_equal(sum(back$share), 1, tolerance = 1e-12)

  # The tilt is real: the back-cast vector is not the t0 vector.
  expect_gt(max(abs(back$share - s0)), 0.1)
})

test_that("the superseded observations of a seam override are counted", {
  shares <- .level1_admin_shares()
  seam <- tibble::tibble(
    area_code = 900L,
    item_prod_code = c(15L, 44L),
    t0 = 1976L
  )
  out <- whep::backcast_admin_shares(shares, seam_extent_a(), seam = seam)

  # 1974 (A1 only, both items) and 1975 (both units, both items) sit
  # below t0 = 1976: 2 + 4 = 6 observed rows superseded.
  expect_equal(seam_count(out, "seam_supersedes_observed"), 6L)
  expect_equal(
    nrow(dplyr::filter(out$shares, treatment == "backcast_t0_geometry")),
    8L
  )
})

test_that("shares sum to 1 per container, item and back-cast year", {
  seam <- tibble::tibble(
    area_code = 900L,
    item_prod_code = c(15L, 44L),
    t0 = 1975L
  )
  out <- whep::backcast_admin_shares(
    .level1_admin_shares(),
    seam_extent_a(),
    seam = seam
  )
  sums <- out$shares |>
    dplyr::filter(!is.na(share)) |>
    dplyr::summarise(
      total = sum(share),
      .by = c(area_code, item_prod_code, year)
    )
  expect_equal(sums$total, rep(1, nrow(sums)), tolerance = 1e-12)
})

test_that("the observed subset still conforms to the T33 contract", {
  seam <- tibble::tibble(
    area_code = 900L,
    item_prod_code = c(15L, 44L),
    t0 = 1975L
  )
  out <- whep::backcast_admin_shares(
    .level1_admin_shares(),
    seam_extent_a(),
    seam = seam
  )
  observed <- out$shares |>
    dplyr::filter(treatment == "observed") |>
    dplyr::select(dplyr::all_of(names(whep::admin_shares_prototype())))

  expect_equal(
    nrow(whep::check_table_schema(observed, whep::admin_shares_schema())),
    0L
  )
  # The produced rows deliberately leave the closed schema: no reported
  # value, and `treatment_year` reserved for the interior-gap rule.
  produced <- dplyr::filter(out$shares, treatment != "observed")
  expect_true(all(is.na(produced$value)))
  expect_true(all(is.na(produced$treatment_year)))
})

# --- Tier A identity, reduction and seam-agnosticism --------------------------

test_that("at t0 the back-cast equals the observed shares exactly", {
  out <- whep::backcast_admin_shares(
    .seam1890_shares(),
    .seam1890_extent()
  )
  at_t0 <- out$shares |>
    dplyr::filter(year == .seam1890_first_observed()) |>
    dplyr::arrange(level_polity_code)
  expected <- .seam1890_shares() |>
    dplyr::filter(year == .seam1890_first_observed()) |>
    dplyr::arrange(level_polity_code)

  expect_equal(at_t0$share, expected$share, tolerance = 1e-8)
  expect_equal(at_t0$treatment, rep("observed", nrow(at_t0)))
})

test_that("shares proportional to the extent reduce to the LUH2 vector", {
  out <- whep::backcast_admin_shares(
    .seam1890_shares(),
    .seam1890_extent()
  )
  compared <- out$shares |>
    dplyr::select(level_polity_code, year, share) |>
    dplyr::inner_join(
      .seam1890_luh2_shares(),
      by = c("level_polity_code", "year")
    )

  expect_equal(nrow(compared), 3L * length(.seam1890_years()))
  expect_equal(compared$share, compared$luh2_share, tolerance = 1e-12)
})

test_that("moving t0 moves treatment, not the shares", {
  shares <- .seam1890_shares()
  extent <- .seam1890_extent()
  early <- whep::backcast_admin_shares(shares, extent)
  late <- whep::backcast_admin_shares(
    shares,
    extent,
    seam = tibble::tibble(area_code = 910L, item_prod_code = 15L, t0 = 1905L)
  )

  key <- c("level_polity_code", "year")
  joined <- dplyr::inner_join(
    dplyr::select(early$shares, dplyr::all_of(key), share, treatment),
    dplyr::select(late$shares, dplyr::all_of(key), share, treatment),
    by = key,
    suffix = c("_early", "_late")
  )
  expect_equal(nrow(joined), nrow(early$shares))
  expect_equal(joined$share_early, joined$share_late, tolerance = 1e-8)

  moved <- dplyr::filter(joined, treatment_early != treatment_late)
  expect_equal(sort(unique(moved$year)), 1900:1904)
  expect_equal(unique(moved$treatment_early), "observed")
  expect_equal(unique(moved$treatment_late), "backcast_t0_geometry")
  expect_equal(seam_count(late, "seam_supersedes_observed"), 15L)
})

test_that("the chained fill and the plan's direct ratio agree", {
  out <- whep::backcast_admin_shares(
    .seam1890_shares(),
    .seam1890_extent()
  )
  extent <- .seam1890_extent()
  t0 <- .seam1890_first_observed()
  anchor <- .seam1890_shares() |>
    dplyr::filter(year == t0) |>
    dplyr::select(level_polity_code, share_t0 = share)

  direct <- extent |>
    dplyr::inner_join(anchor, by = "level_polity_code") |>
    dplyr::inner_join(
      extent |>
        dplyr::filter(year == t0) |>
        dplyr::select(level_polity_code, extent_t0 = extent_ha),
      by = "level_polity_code"
    ) |>
    dplyr::mutate(tilde = share_t0 * extent_ha / extent_t0) |>
    dplyr::mutate(expected = tilde / sum(tilde), .by = year) |>
    dplyr::filter(year < t0)

  compared <- dplyr::inner_join(
    direct,
    dplyr::select(out$shares, level_polity_code, year, share),
    by = c("level_polity_code", "year")
  )
  expect_equal(nrow(compared), 30L)
  expect_equal(compared$share, compared$expected, tolerance = 1e-12)
  expect_equal(seam_count(out, "direct_ratio_repair"), 0L)
})

# --- the four zero cases ------------------------------------------------------

test_that("case (a) holds a zero-extent t0 share outside the renormalisation", {
  shares <- seam_shares(
    c("Z", "Y", "X"),
    rep(1902L, 3),
    c(0.2, 0.5, 0.3)
  )
  extent <- seam_extent(
    rep(c("Z", "Y", "X"), each = 3),
    rep(1900:1902, times = 3),
    c(50, 50, 0, 100, 130, 160, 100, 100, 100)
  )
  out <- whep::backcast_admin_shares(shares, extent)

  expect_equal(seam_count(out, "zero_extent_t0_held"), 1L)
  expect_equal(seam_share_at(out, "Z", 1900L), 0.2)
  expect_equal(seam_share_at(out, "Z", 1901L), 0.2)
  # Siblings share the remaining 0.8 in proportion to their own modulated
  # values: Y = 0.5 * 100/160, X = 0.3 * 100/100 = 0.3.
  sib <- c(0.5 * 100 / 160, 0.3)
  expect_equal(
    seam_share_at(out, "Y", 1900L),
    sib[1] * 0.8 / sum(sib),
    tolerance = 1e-12
  )
  expect_equal(
    seam_share_at(out, "X", 1900L),
    sib[2] * 0.8 / sum(sib),
    tolerance = 1e-12
  )
  expect_equal(
    sum(dplyr::filter(out$shares, year == 1900L)$share),
    1,
    tolerance = 1e-12
  )
})

test_that("case (b) zeroes a zero-extent year and gives its mass away", {
  shares <- seam_shares(c("P", "Q"), rep(1902L, 2), c(0.6, 0.4))
  extent <- seam_extent(
    rep(c("P", "Q"), each = 3),
    rep(1900:1902, times = 2),
    c(0, 100, 150, 100, 100, 100)
  )
  out <- whep::backcast_admin_shares(shares, extent)

  expect_equal(seam_count(out, "zero_extent_year_zeroed"), 1L)
  expect_equal(seam_share_at(out, "P", 1900L), 0)
  expect_equal(seam_share_at(out, "Q", 1900L), 1)
  # 1901 is untouched by the zero case: 0.6 * 100/150 = 0.4 against 0.4.
  expect_equal(
    seam_share_at(out, "P", 1901L),
    0.4 / 0.8,
    tolerance = 1e-12
  )
})

test_that("a zero year later in the chain still yields the plan's ratio", {
  # The growth chain breaks at the zero, so `fill_proxy_growth()` leaves
  # 1900 NA; the direct ratio supplies it and the repair is counted.
  shares <- seam_shares(c("R", "Q"), rep(1902L, 2), c(0.6, 0.4))
  extent <- seam_extent(
    rep(c("R", "Q"), each = 3),
    rep(1900:1902, times = 2),
    c(150, 0, 200, 100, 100, 100)
  )
  out <- whep::backcast_admin_shares(shares, extent)

  expect_equal(seam_count(out, "direct_ratio_repair"), 1L)
  expect_equal(seam_count(out, "zero_extent_year_zeroed"), 1L)
  expect_equal(seam_share_at(out, "R", 1901L), 0)
  expect_equal(
    seam_share_at(out, "R", 1900L),
    0.45 / (0.45 + 0.4),
    tolerance = 1e-12
  )
})

test_that("case (c) refuses a year whose whole unit set has no extent", {
  shares <- seam_shares(c("P", "Q"), rep(1902L, 2), c(0.6, 0.4))
  extent <- seam_extent(
    rep(c("P", "Q"), each = 3),
    rep(1900:1902, times = 2),
    c(0, 100, 150, 0, 100, 100)
  )
  out <- whep::backcast_admin_shares(shares, extent)

  expect_equal(seam_count(out, "zero_sum_year_refused"), 1L)
  expect_equal(seam_count(out, "zero_extent_year_zeroed"), 2L)
  refused <- dplyr::filter(out$shares, year == 1900L)
  expect_true(all(is.na(refused$share)))
  expect_true(all(is.na(refused$treatment)))
  expect_equal(nrow(refused), 2L)
})

test_that("case (d) contributes nothing and is counted", {
  shares <- seam_shares(c("W", "V"), rep(1902L, 2), c(0, 1))
  extent <- seam_extent(
    rep(c("W", "V"), each = 3),
    rep(1900:1902, times = 2),
    c(10, 10, 0, 100, 100, 100)
  )
  out <- whep::backcast_admin_shares(shares, extent)

  expect_equal(seam_count(out, "zero_extent_t0_no_share"), 1L)
  expect_equal(seam_count(out, "zero_extent_t0_held"), 0L)
  expect_equal(seam_share_at(out, "W", 1900L), 0)
  expect_equal(seam_share_at(out, "V", 1900L), 1)
  expect_equal(seam_count(out, "incomplete_unit_set"), 0L)
})

test_that("every diagnostic in the vocabulary has a counter row", {
  out <- whep::backcast_admin_shares(
    .seam1890_shares(),
    .seam1890_extent()
  )
  expect_setequal(out$counters$diagnostic, whep:::.backcast_diag_vocabulary())
  expect_true(all(out$counters$n >= 0))
  expect_equal(sum(out$counters$n), nrow(out$diagnostics))

  # The same identity where the diagnostics are not empty: a diagnostic
  # name outside the vocabulary would be dropped by the counter join and
  # would show up here as a shortfall.
  noisy <- whep::backcast_admin_shares(
    seam_shares(c("Z", "Y"), rep(1902L, 2), c(0.2, 0.8)),
    seam_extent(
      rep(c("Z", "Y"), each = 3),
      rep(1900:1902, times = 2),
      c(50, 50, 0, 100, 130, 160)
    )
  )
  expect_gt(nrow(noisy$diagnostics), 0L)
  expect_equal(sum(noisy$counters$n), nrow(noisy$diagnostics))
  expect_true(all(
    noisy$diagnostics$diagnostic %in% whep:::.backcast_diag_vocabulary()
  ))
})

# --- the residual unit --------------------------------------------------------

test_that("a residual unit is renormalised with the reporting units", {
  shares <- seam_shares(
    c("P", "Q", "A-RESIDUAL"),
    rep(1902L, 3),
    c(0.5, 0.3, 0.2)
  )
  extent <- seam_extent(
    rep(c("P", "Q", "A-RESIDUAL"), each = 3),
    rep(1900:1902, times = 3),
    c(100, 100, 100, 200, 200, 200, 100, 140, 200)
  )
  out <- whep::backcast_admin_shares(shares, extent)

  # The residual's own extent shrinks fastest going back, so its share
  # falls and the reporting units take the mass.
  tilde <- c(0.5 * 1, 0.3 * 1, 0.2 * 100 / 200)
  expect_equal(
    seam_share_at(out, "A-RESIDUAL", 1900L),
    tilde[3] / sum(tilde),
    tolerance = 1e-12
  )
  expect_equal(
    sum(dplyr::filter(out$shares, year == 1900L)$share),
    1,
    tolerance = 1e-12
  )
})

# --- gap rule, max_gap and the clamped slice ----------------------------------

test_that("interior and trailing gaps are refused and counted", {
  shares <- seam_shares(
    c("P", "Q", "P", "Q"),
    c(1901L, 1901L, 1903L, 1903L),
    c(0.6, 0.4, 0.5, 0.5)
  )
  extent <- seam_extent(
    rep(c("P", "Q"), each = 5),
    rep(1900:1904, times = 2),
    rep(100, 10)
  )
  out <- whep::backcast_admin_shares(shares, extent)

  # 1902 sits between two observed years; 1904 after the last one.
  expect_equal(seam_count(out, "interior_gap_refused"), 2L)
  expect_equal(seam_count(out, "trailing_gap_refused"), 2L)
  expect_true(all(is.na(seam_share_at(out, "P", 1902L))))
  expect_equal(unique(out$shares$gap_rule), "refuse_interior")
  expect_equal(out$settings$gap_rule, "refuse_interior")
})

test_that("max_gap bounds the back-cast run and max_gap_linear is inert", {
  shares <- seam_shares(c("P", "Q"), rep(1904L, 2), c(0.6, 0.4))
  extent <- seam_extent(
    rep(c("P", "Q"), each = 5),
    rep(1900:1904, times = 2),
    rep(100, 10)
  )
  bounded <- whep::backcast_admin_shares(
    shares,
    extent,
    settings = list(max_gap = 2)
  )

  # Four back-cast years against a two-year budget: nothing is filled,
  # every year is refused for want of a complete unit set.
  expect_equal(seam_count(bounded, "max_gap_exceeded"), 8L)
  expect_equal(seam_count(bounded, "incomplete_unit_set"), 4L)
  expect_true(all(is.na(dplyr::filter(bounded$shares, year < 1904L)$share)))
  expect_equal(bounded$settings$max_gap, 2)

  # `max_gap_linear` cannot bite while the window ends at t0.
  a <- whep::backcast_admin_shares(
    shares,
    extent,
    settings = list(max_gap_linear = 0)
  )
  b <- whep::backcast_admin_shares(
    shares,
    extent,
    settings = list(max_gap_linear = 3)
  )
  expect_equal(a$shares$share, b$shares$share)
  expect_equal(b$settings$max_gap_linear, 3)
})

test_that("a t0 beyond the extent uses the clamped slice", {
  shares <- seam_shares(
    c("P", "Q"),
    rep(1910L, 2),
    c(0.6, 0.4)
  )
  extent <- seam_extent(
    rep(c("P", "Q"), each = 3),
    rep(1900:1902, times = 2),
    c(100, 150, 200, 100, 100, 100)
  )
  out <- whep::backcast_admin_shares(shares, extent)

  expect_equal(seam_count(out, "luh2_clamped_t0"), 2L)
  produced <- dplyr::filter(out$shares, year <= 1902L)
  expect_equal(unique(produced$treatment), "luh2_clamped")
  # E_u(t0) is E_u(1902); the clamped anchor year reproduces the t0 share.
  expect_equal(seam_share_at(out, "P", 1902L), 0.6, tolerance = 1e-12)
  expect_equal(
    seam_share_at(out, "P", 1900L),
    (0.6 * 100 / 200) / (0.6 * 100 / 200 + 0.4),
    tolerance = 1e-12
  )
})

# --- the extent guard ---------------------------------------------------------

test_that("a flagged extent refuses the series by default", {
  shares <- seam_shares(c("P", "Q"), rep(1903L, 2), c(0.6, 0.4))
  extent <- seam_extent(
    rep(c("P", "Q"), each = 4),
    rep(1900:1903, times = 2),
    c(1000, 1010, 5, 1020, 100, 100, 100, 100)
  )
  out <- whep::backcast_admin_shares(shares, extent)

  expect_gt(seam_count(out, "extent_jump_refused"), 0L)
  expect_equal(seam_count(out, "extent_jump_repaired"), 0L)
  # The refused series keeps its observed rows and gains no others.
  expect_equal(nrow(out$shares), 2L)
  expect_equal(unique(out$shares$treatment), "observed")
})

test_that("repair = TRUE mends an isolated collapse and back-casts on", {
  shares <- seam_shares(c("P", "Q"), rep(1903L, 2), c(0.6, 0.4))
  extent <- seam_extent(
    rep(c("P", "Q"), each = 4),
    rep(1900:1903, times = 2),
    c(1000, 1010, 5, 1020, 100, 100, 100, 100)
  )
  out <- whep::backcast_admin_shares(
    shares,
    extent,
    settings = list(repair = TRUE)
  )

  expect_equal(seam_count(out, "extent_jump_repaired"), 1L)
  expect_equal(seam_count(out, "extent_jump_refused"), 0L)
  # 1902 is repaired to the mean of 1010 and 1020, so P's 1902 share is
  # 0.6 * 1015/1020 against Q's 0.4.
  tilde <- c(0.6 * 1015 / 1020, 0.4)
  expect_equal(
    seam_share_at(out, "P", 1902L),
    tilde[1] / sum(tilde),
    tolerance = 1e-12
  )
  expect_equal(out$settings$repair, TRUE)
})

# --- refusals and guards ------------------------------------------------------

test_that("a series with no observed binding indicator is refused", {
  shares <- seam_shares(c("P", "Q"), rep(1902L, 2), c(0.6, 0.4)) |>
    dplyr::mutate(indicator_used = "production")
  extent <- seam_extent(
    rep(c("P", "Q"), each = 3),
    rep(1900:1902, times = 2),
    rep(100, 6)
  )
  out <- whep::backcast_admin_shares(shares, extent)

  expect_equal(seam_count(out, "no_binding_anchor"), 1L)
  expect_equal(nrow(out$shares), 2L)
})

test_that("a seam t0 with no observation there is refused", {
  shares <- seam_shares(c("P", "Q"), rep(1902L, 2), c(0.6, 0.4))
  extent <- seam_extent(
    rep(c("P", "Q"), each = 3),
    rep(1900:1902, times = 2),
    rep(100, 6)
  )
  out <- whep::backcast_admin_shares(
    shares,
    extent,
    seam = tibble::tibble(area_code = 920L, item_prod_code = 15L, t0 = 1901L)
  )

  expect_equal(seam_count(out, "seam_t0_not_observed"), 1L)
  expect_equal(nrow(out$shares), 2L)
})

test_that("a unit unresolved at t0 refuses its whole series", {
  shares <- seam_shares(c(NA_character_, "Q"), rep(1902L, 2), c(0.6, 0.4))
  extent <- seam_extent(
    rep(c("P", "Q"), each = 3),
    rep(1900:1902, times = 2),
    rep(100, 6)
  )
  out <- whep::backcast_admin_shares(shares, extent)

  expect_equal(seam_count(out, "unresolved_unit_at_t0"), 1L)
  expect_equal(nrow(out$shares), 2L)
})

test_that("a unit-year without an extent row refuses that year", {
  shares <- seam_shares(c("P", "Q"), rep(1902L, 2), c(0.6, 0.4))
  extent <- seam_extent(
    c(rep("P", 3), "Q", "Q"),
    c(1900:1902, 1901L, 1902L),
    c(100, 100, 100, 100, 100)
  )
  out <- whep::backcast_admin_shares(shares, extent)

  expect_equal(seam_count(out, "missing_extent"), 1L)
  expect_equal(seam_count(out, "incomplete_unit_set"), 1L)
  expect_true(all(is.na(dplyr::filter(out$shares, year == 1900L)$share)))
})

test_that("a bad zero_policy, repair or duplicated key aborts", {
  shares <- seam_shares(c("P", "Q"), rep(1902L, 2), c(0.6, 0.4))
  extent <- seam_extent(
    rep(c("P", "Q"), each = 3),
    rep(1900:1902, times = 2),
    rep(100, 6)
  )

  expect_error(
    whep::backcast_admin_shares(
      shares,
      extent,
      settings = list(zero_policy = "hold_inside")
    )
  )
  expect_error(
    whep::backcast_admin_shares(
      shares,
      extent,
      settings = list(repair = NA)
    ),
    "repair"
  )
  # A knob that does not exist is a typo, not a setting: it must abort
  # rather than be dropped, which is the one thing a bundle can lose that
  # eight formals could not.
  expect_error(
    whep::backcast_admin_shares(
      shares,
      extent,
      settings = list(max_gaps = 2)
    ),
    "max_gaps"
  )
  expect_error(
    whep::backcast_admin_shares(shares, extent, settings = list(2)),
    "named list"
  )
  expect_error(
    whep::backcast_admin_shares(dplyr::bind_rows(shares, shares), extent),
    "row key"
  )
  expect_error(
    whep::backcast_admin_shares(
      dplyr::mutate(shares, treatment = "observed"),
      extent
    ),
    "treatment"
  )
  expect_error(
    whep::backcast_admin_shares(
      dplyr::mutate(shares, extent_ha = 1),
      extent
    ),
    "extent_ha"
  )
  expect_error(
    whep::backcast_admin_shares(shares, extent[0, ]),
    "empty"
  )
})

# --- no hardcoded years, no LUH2 read -----------------------------------------

test_that("the seam core hardcodes no calendar year and reads no LUH2", {
  ns <- asNamespace("whep")
  nms <- unique(c(
    "aggregate_unit_extent",
    "check_extent_jumps",
    "backcast_admin_shares",
    ".repair_extent_collapse",
    grep("^\\.(aue|backcast)_", ls(ns, all.names = TRUE), value = TRUE)
  ))
  # Strip covr:::count("...") instrumentation (may wrap across lines when
  # deparsed, and source line numbers >= 1800 otherwise match 18xx-20xx).
  src <- vapply(
    nms,
    function(nm) {
      txt <- paste(
        deparse(get(nm, envir = ns), width.cutoff = 500L),
        collapse = "\n"
      )
      gsub('covr:::count\\(\\s*"[^"]*"\\s*\\)', "", txt, perl = TRUE)
    },
    character(1L)
  )

  expect_false(any(grepl("\\b(18|19|20)[0-9]{2}\\b", src)))
  expect_false(any(grepl("read_luh2_landuse", src)))

  path <- testthat::test_path("..", "..", "R", "admin_shares_seam.R")
  skip_if_not(file.exists(path), "package sources not in the check dir")
  text <- readLines(path, warn = FALSE)
  expect_equal(grep("\\b1961\\b|\\b1850\\b", text), integer(0))
  code <- text[!grepl("^[[:space:]]*#", text)]
  expect_equal(grep("read_luh2_landuse", code), integer(0))
})

test_that("a non-binding indicator at t0 is not an anchor", {
  # A production row sitting beside the binding area row at t0 must not
  # become a second anchor for the same unit: it would double the unit in
  # the renormalisation and halve every back-cast share.
  area <- seam_shares(c("P", "Q"), rep(1902L, 2), c(0.6, 0.4))
  production <- area |>
    dplyr::mutate(indicator_used = "production", share = c(0.7, 0.3))
  extent <- seam_extent(
    rep(c("P", "Q"), each = 3),
    rep(1900:1902, times = 2),
    c(100, 150, 200, 100, 100, 100)
  )
  out <- whep::backcast_admin_shares(
    dplyr::bind_rows(area, production),
    extent
  )

  back <- dplyr::filter(out$shares, year == 1900L)
  expect_equal(nrow(back), 2L)
  expect_equal(unique(back$indicator_used), "area_harvested")
  expect_equal(
    seam_share_at(out, "P", 1900L),
    (0.6 * 100 / 200) / (0.6 * 100 / 200 + 0.4),
    tolerance = 1e-12
  )
  # The production rows pass through untouched.
  passed <- dplyr::filter(out$shares, indicator_used == "production")
  expect_equal(nrow(passed), 2L)
  expect_equal(passed$share, c(0.7, 0.3))
})

test_that("an extent keyed more finely than the shares aborts", {
  shares <- seam_shares(c("P", "Q"), rep(1902L, 2), c(0.6, 0.4))
  extent <- seam_extent(
    rep(c("P", "Q"), each = 3),
    rep(1900:1902, times = 2),
    rep(100, 6)
  ) |>
    tidyr::crossing(luh2_type = c("c3ann", "c4ann"))

  expect_error(
    whep::backcast_admin_shares(shares, extent),
    "more than one"
  )
})

test_that("an empty shares table and a one-year extent are no-ops", {
  proto <- tibble::tibble(
    area_code = integer(),
    level = integer(),
    item_prod_code = integer(),
    indicator_used = character(),
    level_polity_code = character(),
    year = integer(),
    share = double(),
    treatment_year = character()
  )
  empty <- whep::backcast_admin_shares(
    proto,
    seam_extent("U1", 1900L, 100)
  )
  expect_equal(nrow(empty$shares), 0L)
  expect_equal(nrow(empty$diagnostics), 0L)
  expect_equal(
    nrow(empty$counters),
    length(whep:::.backcast_diag_vocabulary())
  )

  # One year of extent, with t0 on it: nothing precedes the seam.
  out <- whep::backcast_admin_shares(
    seam_shares(c("U1", "U2"), rep(1900L, 2), c(0.6, 0.4)),
    seam_extent(c("U1", "U2"), rep(1900L, 2), c(100, 200))
  )
  expect_equal(out$shares$share, c(0.6, 0.4))
  expect_equal(out$shares$treatment, rep("observed", 2))
  expect_equal(nrow(out$diagnostics), 0L)
})

test_that("a residual is refused where the units sit at two depths", {
  mixed_depth <- seam_grid_a() |>
    dplyr::mutate(
      level = dplyr::if_else(
        level_polity_code == "A-A2-1975-2100",
        2L,
        level
      )
    )
  expect_error(
    whep::aggregate_unit_extent(
      .level1_gridded_cropland(),
      mixed_depth,
      "cropland_ha",
      container_frac = .level1_level0_shares(),
      residual_code = "A-RESIDUAL"
    ),
    "different"
  )
})

# --- Policy 11: pure polity_code-only execution and numerical parity ----------

test_that("aggregate_unit_extent runs on pure polity_code with exact parity", {
  grid_legacy <- seam_grid_a()
  grid_polity <- grid_legacy |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-area_code)
  cfrac_legacy <- .level1_level0_shares()
  cfrac_polity <- cfrac_legacy |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-area_code)
  cropland <- seam_tilted_cropland()

  ext_legacy <- whep::aggregate_unit_extent(
    cropland,
    grid_legacy,
    "cropland_ha",
    container_frac = cfrac_legacy,
    residual_code = "A-RESIDUAL"
  )
  ext_polity <- whep::aggregate_unit_extent(
    cropland,
    grid_polity,
    "cropland_ha",
    container_frac = cfrac_polity,
    residual_code = "A-RESIDUAL"
  )

  expect_false("area_code" %in% names(ext_polity))
  expect_true("polity_code" %in% names(ext_polity))
  expect_equal(unique(ext_polity$polity_code), "ESP-1800-2025")
  expect_equal(
    dplyr::select(ext_polity, -polity_code),
    dplyr::select(ext_legacy, -area_code),
    tolerance = 1e-12
  )

  # Boundary-1 promotion of reporting_polity_code without area_code.
  grid_rep <- dplyr::rename(grid_polity, reporting_polity_code = polity_code)
  ext_rep <- whep::aggregate_unit_extent(cropland, grid_rep, "cropland_ha")
  expect_false("area_code" %in% names(ext_rep))
  expect_equal(
    ext_rep,
    whep::aggregate_unit_extent(cropland, grid_polity, "cropland_ha")
  )
})

test_that("check_extent_jumps runs on pure polity_code with exact parity", {
  ext_legacy <- seam_extent(
    rep("Z1", 4),
    1900:1903,
    c(1000, 1010, 5, 1020)
  )
  ext_polity <- ext_legacy |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-area_code)

  flags_legacy <- whep::check_extent_jumps(ext_legacy)
  flags_polity <- whep::check_extent_jumps(ext_polity)

  expect_false("area_code" %in% names(flags_polity))
  expect_true("polity_code" %in% names(flags_polity))
  expect_equal(
    dplyr::select(flags_polity, -polity_code),
    dplyr::select(flags_legacy, -area_code)
  )
})

test_that("backcast_admin_shares runs on pure polity_code with exact parity", {
  shares_legacy <- .level1_admin_shares()
  extent_legacy <- seam_extent_a()
  seam_legacy <- tibble::tibble(
    area_code = 900L,
    item_prod_code = c(15L, 44L),
    t0 = 1975L
  )

  shares_polity <- shares_legacy |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-area_code)
  extent_polity <- extent_legacy |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-area_code)
  seam_polity <- seam_legacy |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-area_code)

  out_legacy <- whep::backcast_admin_shares(
    shares_legacy,
    extent_legacy,
    seam = seam_legacy
  )
  out_polity <- whep::backcast_admin_shares(
    shares_polity,
    extent_polity,
    seam = seam_polity
  )

  expect_false("area_code" %in% names(out_polity$shares))
  expect_false("area_code" %in% names(out_polity$diagnostics))
  expect_true("polity_code" %in% names(out_polity$shares))
  expect_true("polity_code" %in% names(out_polity$diagnostics))
  expect_equal(
    dplyr::select(out_polity$shares, -polity_code),
    dplyr::select(out_legacy$shares, -area_code),
    tolerance = 1e-12
  )
  expect_equal(out_polity$counters, out_legacy$counters)
  expect_equal(
    dplyr::select(out_polity$diagnostics, -polity_code),
    dplyr::select(out_legacy$diagnostics, -area_code)
  )
  expect_true(all(out_polity$diagnostics$polity_code == "ESP-1800-2025"))

  # Share conservation holds natively on polity_code.
  sums <- out_polity$shares |>
    dplyr::filter(!is.na(share)) |>
    dplyr::summarise(
      total = sum(share),
      .by = c(polity_code, item_prod_code, year)
    )
  expect_equal(sums$total, rep(1, nrow(sums)), tolerance = 1e-12)
})

test_that("backcast_admin_shares matches real FAOSTAT area_code and polity_code", {
  shares_legacy <- seam_shares(
    c("A1", "A2"),
    rep(1992L, 2),
    c(0.6, 0.4),
    area_code = 203L
  )
  extent_legacy <- seam_extent(
    rep(c("A1", "A2"), each = 3),
    rep(1990:1992, times = 2),
    c(800, 900, 1000, 600, 550, 500),
    area_code = 203L
  )
  shares_polity <- shares_legacy |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-area_code)
  extent_polity <- extent_legacy |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-area_code)

  out_legacy <- whep::backcast_admin_shares(shares_legacy, extent_legacy)
  out_polity <- whep::backcast_admin_shares(shares_polity, extent_polity)
  out_mixed <- whep::backcast_admin_shares(shares_polity, extent_legacy)

  expect_equal(
    dplyr::select(out_polity$shares, -polity_code),
    dplyr::select(out_legacy$shares, -area_code),
    tolerance = 1e-12
  )
  expect_equal(out_mixed$shares, out_polity$shares, tolerance = 1e-12)
  expect_false("area_code" %in% names(out_mixed$shares))
})

test_that("aggregate_unit_extent and backcast_admin_shares preserve restricted provenance without selfref leak", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  grid_p <- seam_grid_a() |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  cfrac_p <- .level1_level0_shares() |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  crop <- seam_tilted_cropland()

  out_aue_plain <- whep::aggregate_unit_extent(
    crop,
    grid_p,
    "cropland_ha",
    container_frac = cfrac_p,
    residual_code = "A-RESIDUAL"
  )
  expect_null(attr(out_aue_plain, ".internal.selfref"))
  expect_equal(whep::whep_data_access(out_aue_plain), "unknown")

  out_aue_res <- whep::aggregate_unit_extent(
    mark_res(crop),
    grid_p,
    "cropland_ha",
    container_frac = cfrac_p,
    residual_code = "A-RESIDUAL"
  )
  expect_null(attr(out_aue_res, ".internal.selfref"))
  expect_equal(whep::whep_data_access(out_aue_res), "restricted")

  # Duplicate cell-year rows in gridded input still aggregate cleanly.
  dup_crop <- dplyr::bind_rows(
    dplyr::mutate(crop, cropland_ha = cropland_ha * 0.4),
    dplyr::mutate(crop, cropland_ha = cropland_ha * 0.6)
  )
  out_dup <- whep::aggregate_unit_extent(dup_crop, grid_p, "cropland_ha")
  out_ref <- whep::aggregate_unit_extent(crop, grid_p, "cropland_ha")
  expect_equal(out_dup, out_ref, tolerance = 1e-12)

  # backcast_admin_shares propagates restricted provenance and emits no selfref.
  sh <- seam_shares(c("A1", "A2"), rep(1992L, 2L), c(0.6, 0.4)) |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  ex <- seam_extent(
    rep(c("A1", "A2"), each = 4L),
    rep(1989L:1992L, times = 2L),
    c(800, 0, 900, 1000, 500, 550, 600, 650)
  ) |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")

  bc_plain <- whep::backcast_admin_shares(sh, ex)
  expect_null(attr(bc_plain$shares, ".internal.selfref"))
  expect_equal(whep::whep_data_access(bc_plain$shares), "unknown")
  expect_equal(
    bc_plain$counters$n[bc_plain$counters$diagnostic == "direct_ratio_repair"],
    1L
  )

  bc_res <- whep::backcast_admin_shares(mark_res(sh), ex)
  expect_null(attr(bc_res$shares, ".internal.selfref"))
  expect_equal(whep::whep_data_access(bc_res$shares), "restricted")

  bc_res_ext <- whep::backcast_admin_shares(sh, mark_res(ex))
  expect_equal(whep::whep_data_access(bc_res_ext$shares), "restricted")
})

# --- Expanded offline invariants, edge cases, and branch coverage -------------

test_that("aggregate_unit_extent computes positive residuals and conserves container mass", {
  grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~level_polity_code, ~level, ~cell_area_frac,
    10.25, 40.25, "ESP-1800-2025", "ESP-A1",           1L,     0.6,
    10.75, 40.25, "ESP-1800-2025", "ESP-A2",           1L,     0.5,
    10.25, 40.25, "FRA-1800-2025", "FRA-B1",           1L,     0.2
  )
  # Container ESP owns 0.8 of cell 1, 0.9 of cell 2, and 1.0 of cell 3 (no
  # level-1 unit touches cell 3). Container FRA owns 0.2 of cell 1 (exact).
  cfrac <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    10.25, 40.25, "ESP-1800-2025", 0.8,
    10.75, 40.25, "ESP-1800-2025", 0.9,
    11.25, 40.25, "ESP-1800-2025", 1.0,
    10.25, 40.25, "FRA-1800-2025", 0.2
  )
  cells <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    10.25, 40.25, 1900L, 1000,
    10.75, 40.25, 1900L, 2000,
    11.25, 40.25, 1900L,  500,
    10.25, 40.25, 1901L, 1200,
    10.75, 40.25, 1901L, 1800,
    11.25, 40.25, 1901L,  600
  )

  out <- whep::aggregate_unit_extent(
    cells,
    grid,
    "cropland_ha",
    container_frac = cfrac,
    residual_code = "RES-UNIT"
  )

  esp_res_1900 <- out |>
    dplyr::filter(
      polity_code == "ESP-1800-2025",
      level_polity_code == "RES-UNIT",
      year == 1900L
    ) |>
    dplyr::pull(extent_ha)
  # Residual sums 0.2 of cell 1 (200), 0.4 of cell 2 (800), and cell 3 (500).
  expect_equal(esp_res_1900, 1500, tolerance = 1e-12)

  # Container total conservation across all polities and years.
  by_pol_yr <- out |>
    dplyr::summarise(total = sum(extent_ha), .by = c(polity_code, year)) |>
    dplyr::arrange(polity_code, year)
  expected <- dplyr::inner_join(
    cells,
    cfrac,
    by = c("lon", "lat"),
    relationship = "many-to-many"
  ) |>
    dplyr::summarise(
      expected = sum(cropland_ha * cell_area_frac),
      .by = c(polity_code, year)
    ) |>
    dplyr::arrange(polity_code, year)
  expect_equal(by_pol_yr$total, expected$expected, tolerance = 1e-12)
})

test_that("aggregate_unit_extent clamps tiny negative residuals and aborts larger ones", {
  grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~level_polity_code, ~level, ~cell_area_frac,
    10.25, 40.25, "ESP-1800-2025", "A1",               1L,     0.5 + 1e-11,
    10.25, 40.25, "ESP-1800-2025", "A2",               1L,     0.5
  )
  cfrac <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    10.25, 40.25, "ESP-1800-2025", 1.0
  )
  cells <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    10.25, 40.25, 1900L, 1000
  )

  # Within default tolerance (1e-8): clamped to 0 without error.
  clamped <- whep::aggregate_unit_extent(
    cells,
    grid,
    "cropland_ha",
    container_frac = cfrac,
    residual_code = "RES"
  )
  expect_equal(
    clamped$extent_ha[clamped$level_polity_code == "RES"],
    0
  )

  # Tightening tolerance below the overshoot aborts naming the container.
  expect_error(
    whep::aggregate_unit_extent(
      cells,
      grid,
      "cropland_ha",
      container_frac = cfrac,
      residual_code = "RES",
      tolerance = 1e-12
    ),
    "negative beyond"
  )

  # Gross overshoot fails under default tolerance as well.
  grid_over <- dplyr::mutate(grid, cell_area_frac = c(0.7, 0.5))
  err <- expect_error(
    whep::aggregate_unit_extent(
      cells,
      grid_over,
      "cropland_ha",
      container_frac = cfrac,
      residual_code = "RES"
    ),
    "ESP-1800-2025"
  )
  expect_match(conditionMessage(err), "negative beyond")
})

test_that("aggregate_unit_extent supports mixed extent_by keys, default weights, and interleaved lookups", {
  grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~level_polity_code, ~level, ~cell_area_frac,
    10.25, 40.25, "ESP-1800-2025", "A1",               1L,     1.0,
    10.75, 40.25, "ESP-1800-2025", "A2",               1L,     0.5
  )
  cells <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~luh2_type, ~cropland_ha, ~pasture_ha,
    10.25, 40.25, 1900L, "c3ann",    100,          40,
    10.25, 40.25, 1900L, "c4ann",    200,          60,
    10.75, 40.25, 1900L, "c3ann",    300,          80,
    10.75, 40.25, 1900L, "c4ann",    400,         100
  )
  # Lookup without weight column defaults to weight = 1; interleaved rows for
  # "other" must sort and aggregate identically to contiguous rows.
  lkp_inter <- tibble::tribble(
    ~species_group, ~quantity,
    "other",        "cropland_ha",
    "pigs",         "cropland_ha",
    "other",        "pasture_ha"
  )
  lkp_sort <- dplyr::arrange(lkp_inter, species_group, quantity)

  out_inter <- whep::aggregate_unit_extent(
    cells,
    grid,
    lkp_inter,
    extent_by = c("luh2_type", "species_group")
  )
  out_sort <- whep::aggregate_unit_extent(
    cells,
    grid,
    lkp_sort,
    extent_by = c("luh2_type", "species_group")
  )
  expect_equal(out_inter, out_sort, tolerance = 1e-12)
  expect_true(all(c("luh2_type", "species_group") %in% names(out_inter)))

  a1_c4_other <- out_inter |>
    dplyr::filter(
      level_polity_code == "A1",
      luh2_type == "c4ann",
      species_group == "other"
    )
  expect_equal(a1_c4_other$extent_ha, 200 + 60)
  expect_equal(a1_c4_other$extent_basis, "cropland_ha+pasture_ha")
})

test_that("aggregate_unit_extent handles 0-row, disjoint-cell, and legacy empty-gridded inputs", {
  grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~level_polity_code, ~level, ~cell_area_frac,
    10.25, 40.25, "ESP-1800-2025", "A1",               1L,     1.0
  )
  cells <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    10.25, 40.25, 1900L, 1000
  )

  # 0-row gridded, 0-row grid, 0-row lookup, and spatially disjoint cells.
  out_g0 <- whep::aggregate_unit_extent(cells[0, ], grid, "cropland_ha")
  expect_equal(nrow(out_g0), 0L)
  expect_true(is.integer(out_g0$level))
  expect_named(
    out_g0,
    c(
      "polity_code",
      "level_polity_code",
      "level",
      "year",
      "extent_ha",
      "extent_basis"
    )
  )

  out_c0 <- whep::aggregate_unit_extent(cells, grid[0, ], "cropland_ha")
  expect_equal(nrow(out_c0), 0L)
  expect_named(out_c0, names(out_g0))

  lkp0 <- tibble::tibble(
    species_group = character(),
    quantity = character(),
    weight = numeric()
  )
  out_l0 <- whep::aggregate_unit_extent(
    cells,
    grid,
    lkp0,
    extent_by = "species_group"
  )
  expect_equal(nrow(out_l0), 0L)
  expect_true("species_group" %in% names(out_l0))

  disjoint <- dplyr::mutate(cells, lon = 99.25)
  expect_equal(
    nrow(whep::aggregate_unit_extent(disjoint, grid, "cropland_ha")),
    0L
  )

  # Legacy area_code round-trip when gridded has 0 rows (ref_year = NA).
  grid_leg <- grid |>
    dplyr::mutate(area_code = 203L) |>
    dplyr::select(-polity_code)
  out_leg0 <- whep::aggregate_unit_extent(cells[0, ], grid_leg, "cropland_ha")
  expect_equal(nrow(out_leg0), 0L)
  expect_true("area_code" %in% names(out_leg0))
  expect_false("polity_code" %in% names(out_leg0))
})

test_that("aggregate_unit_extent validates quantity, extent_by, and required columns", {
  grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~level_polity_code, ~level, ~cell_area_frac,
    10.25, 40.25, "ESP-1800-2025", "A1",               1L,     1.0
  )
  cells <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    10.25, 40.25, 1900L, 1000
  )

  expect_error(
    whep::aggregate_unit_extent(cells, grid, character(0)),
    "at least one column"
  )
  expect_error(
    whep::aggregate_unit_extent(cells, grid, c("cropland_ha", NA_character_)),
    "at least one column"
  )
  expect_error(
    whep::aggregate_unit_extent(cells, grid, 42),
    "character vector or a lookup"
  )
  expect_error(
    whep::aggregate_unit_extent(
      cells,
      grid,
      tibble::tibble(col = "cropland_ha")
    ),
    "quantity"
  )
  expect_error(
    whep::aggregate_unit_extent(
      cells,
      grid,
      tibble::tibble(quantity = "cropland_ha", weight = "one")
    ),
    "numeric"
  )
  expect_error(
    whep::aggregate_unit_extent(
      cells,
      grid,
      tibble::tibble(quantity = "cropland_ha", weight = NA_real_)
    ),
    "numeric"
  )
  expect_error(
    whep::aggregate_unit_extent(
      cells,
      grid,
      tibble::tibble(species_group = "pigs", quantity = "cropland_ha")
    ),
    "extent_by"
  )
  expect_error(
    whep::aggregate_unit_extent(
      dplyr::mutate(cells, species_group = "pigs"),
      grid,
      tibble::tibble(species_group = "pigs", quantity = "cropland_ha"),
      extent_by = "species_group"
    ),
    "both"
  )
  expect_error(
    whep::aggregate_unit_extent(
      cells,
      dplyr::select(grid, -cell_area_frac),
      "cropland_ha"
    ),
    "cell_area_frac"
  )
  expect_error(
    whep::aggregate_unit_extent(
      cells,
      grid,
      "cropland_ha",
      container_frac = tibble::tibble(lon = 10.25, lat = 40.25),
      residual_code = "RES"
    ),
    "polity_code"
  )
})

test_that("aggregate_unit_extent propagates restricted provenance from grid, container, and lookup", {
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }
  grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~level_polity_code, ~level, ~cell_area_frac,
    10.25, 40.25, "ESP-1800-2025", "A1",               1L,     0.8
  )
  cfrac <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    10.25, 40.25, "ESP-1800-2025", 1.0
  )
  cells <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    10.25, 40.25, 1900L, 1000
  )
  lkp <- tibble::tribble(
    ~species_group, ~quantity,     ~weight,
    "pigs",         "cropland_ha", 1
  )

  out_grid <- whep::aggregate_unit_extent(cells, mark_res(grid), "cropland_ha")
  out_cf <- whep::aggregate_unit_extent(
    cells,
    grid,
    "cropland_ha",
    container_frac = mark_res(cfrac),
    residual_code = "RES"
  )
  out_lkp <- whep::aggregate_unit_extent(
    cells,
    grid,
    mark_res(lkp),
    extent_by = "species_group"
  )

  for (res in list(out_grid, out_cf, out_lkp)) {
    expect_s3_class(res, "whep_restricted_tbl")
    expect_identical(whep::whep_data_access(res), "restricted")
    expect_null(attr(res, ".internal.selfref"))
  }
})

test_that("check_extent_jumps validates inputs, handles empty/1-row, and isolates series", {
  expect_error(
    whep::check_extent_jumps(tibble::tibble(year = 1900L)),
    "extent_ha"
  )
  expect_error(
    whep::check_extent_jumps(tibble::tibble(extent_ha = 100)),
    "year"
  )

  ex <- seam_extent(rep("Z1", 4L), 1900:1903, c(50, 50, 1, 50))
  expect_equal(nrow(whep::check_extent_jumps(ex[0, ])), 0L)
  expect_equal(nrow(whep::check_extent_jumps(ex[1, ])), 0L)

  # min_value gates small-scale collapses.
  expect_equal(nrow(whep::check_extent_jumps(ex, min_value = 0)), 2L)
  expect_equal(nrow(whep::check_extent_jumps(ex, min_value = 100)), 0L)

  # Two smooth series at very different scales never cross-flag.
  multi <- dplyr::bind_rows(
    seam_extent(rep("BIG", 3L), 1900:1902, c(10000, 10200, 10400)),
    seam_extent(rep("TINY", 3L), 1900:1902, c(10, 11, 12))
  )
  expect_equal(nrow(whep::check_extent_jumps(multi)), 0L)

  # Tightening ratio_bounds flags a 15% jump that defaults ignore.
  step <- seam_extent(rep("Z1", 3L), 1900:1902, c(100, 115, 115))
  expect_equal(nrow(whep::check_extent_jumps(step)), 0L)
  expect_equal(
    whep::check_extent_jumps(step, ratio_bounds = c(0.9, 1.1))$year,
    1901L
  )
})

test_that("held_share_exceeds_one refuses back-cast years when held shares exceed 1", {
  shares <- seam_shares(c("P", "Q", "R"), rep(1902L, 3L), c(0.7, 0.5, 0.1))
  extent <- seam_extent(
    rep(c("P", "Q", "R"), each = 3L),
    rep(1900:1902, times = 3L),
    c(10, 10, 0, 10, 10, 0, 100, 100, 100)
  )
  out <- whep::backcast_admin_shares(shares, extent)

  expect_equal(seam_count(out, "zero_extent_t0_held"), 2L)
  expect_equal(seam_count(out, "held_share_exceeds_one"), 2L)
  back <- dplyr::filter(out$shares, year < 1902L)
  expect_true(all(is.na(back$share)))
  expect_true(all(is.na(back$treatment)))
})

test_that("zero-case interactions: all-held, case (a) over (b), and case (a)+(c)", {
  # All units held (hold_sum == 1, target == 0): every unit keeps its t0 share.
  sh_all <- seam_shares(c("P", "Q"), rep(1902L, 2L), c(0.6, 0.4))
  ex_all <- seam_extent(
    rep(c("P", "Q"), each = 3L),
    rep(1900:1902, times = 2L),
    c(50, 50, 0, 80, 80, 0)
  )
  out_all <- whep::backcast_admin_shares(sh_all, ex_all)
  expect_equal(seam_count(out_all, "zero_extent_t0_held"), 2L)
  expect_equal(seam_count(out_all, "zero_sum_year_refused"), 0L)
  expect_equal(seam_share_at(out_all, "P", 1900L), 0.6)
  expect_equal(seam_share_at(out_all, "Q", 1900L), 0.4)

  # Case (a) takes precedence over (b): held unit with E_u(t) == 0 is NOT
  # zeroed and NOT counted in zero_extent_year_zeroed.
  ex_ab <- seam_extent(
    rep(c("P", "Q"), each = 3L),
    rep(1900:1902, times = 2L),
    c(0, 50, 0, 100, 100, 100)
  )
  out_ab <- whep::backcast_admin_shares(sh_all, ex_ab)
  expect_equal(seam_count(out_ab, "zero_extent_t0_held"), 1L)
  expect_equal(seam_count(out_ab, "zero_extent_year_zeroed"), 0L)
  expect_equal(seam_share_at(out_ab, "P", 1900L), 0.6)
  expect_equal(seam_share_at(out_ab, "Q", 1900L), 0.4)

  # Case (a) + (c): one unit held (0.6) while sole sibling has E_u(1900) == 0
  # -> target = 0.4 > 0, sib_sum = 0 -> whole 1900 year refused.
  ex_ac <- seam_extent(
    rep(c("P", "Q"), each = 3L),
    rep(1900:1902, times = 2L),
    c(50, 50, 0, 0, 100, 100)
  )
  out_ac <- whep::backcast_admin_shares(sh_all, ex_ac)
  expect_equal(seam_count(out_ac, "zero_sum_year_refused"), 1L)
  expect_true(all(is.na(dplyr::filter(out_ac$shares, year == 1900L)$share)))
  expect_equal(seam_share_at(out_ac, "P", 1901L), 0.6)
  expect_equal(seam_share_at(out_ac, "Q", 1901L), 0.4)
})

test_that("post-seam extent jumps are ignored and unrepairable jumps refuse cleanly", {
  shares <- seam_shares(c("P", "Q"), rep(1902L, 2L), c(0.6, 0.4))

  # Collapse in 1904 lies strictly after t0 = 1902: must NOT refuse.
  ex_post <- seam_extent(
    rep(c("P", "Q"), each = 6L),
    rep(1900:1905, times = 2L),
    c(1000, 1010, 1020, 1030, 5, 1040, rep(100, 6L))
  )
  out_post <- whep::backcast_admin_shares(shares, ex_post)
  expect_equal(seam_count(out_post, "extent_jump_refused"), 0L)
  expect_equal(seam_count(out_post, "extent_jump_repaired"), 0L)
  expect_false(anyNA(dplyr::filter(out_post$shares, year < 1902L)$share))

  # Two consecutive collapses cannot be repaired even with repair = TRUE.
  sh_04 <- seam_shares(c("P", "Q"), rep(1904L, 2L), c(0.6, 0.4))
  ex_two <- seam_extent(
    rep(c("P", "Q"), each = 5L),
    rep(1900:1904, times = 2L),
    c(1000, 5, 5, 1010, 1020, rep(100, 5L))
  )
  out_two <- whep::backcast_admin_shares(
    sh_04,
    ex_two,
    settings = list(repair = TRUE)
  )
  expect_equal(seam_count(out_two, "extent_jump_repaired"), 0L)
  expect_gt(seam_count(out_two, "extent_jump_refused"), 0L)
  expect_true(all(grepl("repair insufficient", out_two$diagnostics$detail)))

  # Collapse with neighbours below min_neighbour_ha (100) stays un-repaired
  # under default setting, and repairs cleanly once min_neighbour_ha is lowered.
  sh_03 <- seam_shares(c("P", "Q"), rep(1903L, 2L), c(0.6, 0.4))
  ex_small <- seam_extent(
    rep(c("P", "Q"), each = 4L),
    rep(1900:1903, times = 2L),
    c(50, 50, 0.2, 50, rep(100, 4L))
  )
  out_no <- whep::backcast_admin_shares(
    sh_03,
    ex_small,
    settings = list(repair = TRUE)
  )
  expect_equal(seam_count(out_no, "extent_jump_repaired"), 0L)
  expect_gt(seam_count(out_no, "extent_jump_refused"), 0L)

  out_yes <- whep::backcast_admin_shares(
    sh_03,
    ex_small,
    settings = list(repair = TRUE, min_neighbour_ha = 10)
  )
  expect_equal(seam_count(out_yes, "extent_jump_repaired"), 1L)
  expect_equal(seam_count(out_yes, "extent_jump_refused"), 0L)
  expect_equal(seam_share_at(out_yes, "P", 1902L), 0.6, tolerance = 1e-12)
})

test_that("extent jump in one polity leaves another polity's back-cast intact", {
  sh <- dplyr::bind_rows(
    seam_shares(c("P1", "P2"), rep(1903L, 2L), c(0.6, 0.4), area_code = 920L),
    seam_shares(c("Q1", "Q2"), rep(1903L, 2L), c(0.7, 0.3), area_code = 921L)
  )
  ex <- dplyr::bind_rows(
    seam_extent(
      rep(c("P1", "P2"), each = 4L),
      rep(1900:1903, times = 2L),
      c(1000, 1010, 5, 1020, rep(100, 4L)),
      area_code = 920L
    ),
    seam_extent(
      rep(c("Q1", "Q2"), each = 4L),
      rep(1900:1903, times = 2L),
      c(800, 900, 950, 1000, rep(500, 4L)),
      area_code = 921L
    )
  )

  out <- whep::backcast_admin_shares(sh, ex)
  a920_back <- dplyr::filter(
    out$shares,
    area_code == 920L,
    treatment == "backcast_t0_geometry"
  )
  a921_back <- dplyr::filter(
    out$shares,
    area_code == 921L,
    treatment == "backcast_t0_geometry"
  )
  expect_equal(nrow(a920_back), 0L)
  expect_equal(nrow(a921_back), 6L)
  sums <- a921_back |>
    dplyr::summarise(total = sum(share), .by = year)
  expect_equal(sums$total, rep(1, 3L), tolerance = 1e-12)
})

test_that("single-unit series, missing calendar year, and t0 before extent behave cleanly", {
  # Single-unit series: share == 1 wherever E > 0, refused where E == 0.
  sh_one <- seam_shares("SOLO", 1902L, 1.0)
  ex_one <- seam_extent(rep("SOLO", 3L), 1900:1902, c(0, 80, 100))
  out_one <- whep::backcast_admin_shares(sh_one, ex_one)
  expect_equal(seam_share_at(out_one, "SOLO", 1901L), 1, tolerance = 1e-12)
  expect_true(is.na(seam_share_at(out_one, "SOLO", 1900L)))
  expect_equal(seam_count(out_one, "zero_sum_year_refused"), 1L)

  # Missing calendar year 1901 in extent: 1901 refused, 1900 repaired directly.
  sh_gap <- seam_shares(c("P", "Q"), rep(1902L, 2L), c(0.6, 0.4))
  ex_gap <- seam_extent(
    rep(c("P", "Q"), each = 2L),
    c(1900L, 1902L, 1900L, 1902L),
    c(150, 200, 100, 100)
  )
  out_gap <- whep::backcast_admin_shares(sh_gap, ex_gap)
  expect_equal(seam_count(out_gap, "missing_extent"), 2L)
  expect_equal(seam_count(out_gap, "direct_ratio_repair"), 2L)
  expect_equal(seam_count(out_gap, "incomplete_unit_set"), 1L)
  expect_true(all(is.na(dplyr::filter(out_gap$shares, year == 1901L)$share)))
  expect_equal(
    seam_share_at(out_gap, "P", 1900L),
    (0.6 * 150 / 200) / (0.6 * 150 / 200 + 0.4),
    tolerance = 1e-12
  )

  # t0 strictly before min(extent$year): observed rows survive, later extent
  # years are flagged as trailing gaps.
  sh_early <- seam_shares(c("P", "Q"), rep(1900L, 2L), c(0.6, 0.4))
  ex_late <- seam_extent(
    rep(c("P", "Q"), each = 3L),
    rep(1902:1904, times = 2L),
    rep(100, 6L)
  )
  out_early <- whep::backcast_admin_shares(sh_early, ex_late)
  expect_equal(seam_count(out_early, "trailing_gap_refused"), 6L)
  expect_equal(
    dplyr::filter(out_early$shares, year == 1900L)$share,
    c(0.6, 0.4)
  )
  expect_true(all(is.na(dplyr::filter(out_early$shares, year >= 1902L)$share)))
})

test_that("max_gap boundary, non-observed treatment_year, and custom binding_indicator work", {
  sh <- seam_shares(c("P", "Q"), rep(1902L, 2L), c(0.6, 0.4))
  ex <- seam_extent(
    rep(c("P", "Q"), each = 3L),
    rep(1900:1902, times = 2L),
    c(100, 150, 200, 100, 100, 100)
  )

  # Exact boundary: 2 back-cast years pass with max_gap = 2, fail with 1 or 0.
  ok2 <- whep::backcast_admin_shares(sh, ex, settings = list(max_gap = 2))
  expect_equal(seam_count(ok2, "max_gap_exceeded"), 0L)
  expect_false(anyNA(ok2$shares$share))

  fail0 <- whep::backcast_admin_shares(sh, ex, settings = list(max_gap = 0))
  expect_equal(seam_count(fail0, "max_gap_exceeded"), 4L)
  expect_true(all(is.na(dplyr::filter(fail0$shares, year < 1902L)$share)))

  expect_error(
    whep::backcast_admin_shares(sh, ex, settings = list(max_gap = -1))
  )

  # Interpolated rows before the first observed row are ignored for t0 and
  # superseded by the back-cast; interpolated-only series has no anchor.
  sh_interp <- dplyr::bind_rows(
    seam_shares(c("P", "Q"), rep(1900L, 2L), c(0.5, 0.5)) |>
      dplyr::mutate(treatment_year = "interpolated"),
    sh
  )
  out_int <- whep::backcast_admin_shares(sh_interp, ex)
  expect_equal(seam_count(out_int, "seam_supersedes_observed"), 2L)
  expect_equal(
    seam_share_at(out_int, "P", 1900L),
    (0.6 * 100 / 200) / (0.6 * 100 / 200 + 0.4),
    tolerance = 1e-12
  )

  only_int <- dplyr::mutate(sh, treatment_year = "interpolated")
  expect_equal(
    seam_count(whep::backcast_admin_shares(only_int, ex), "no_binding_anchor"),
    1L
  )

  # Custom binding_indicator anchors on production rows.
  sh_prod <- dplyr::mutate(sh, indicator_used = "production")
  out_prod <- whep::backcast_admin_shares(
    sh_prod,
    ex,
    binding_indicator = "production"
  )
  expect_equal(out_prod$settings$binding_indicator, "production")
  expect_equal(seam_count(out_prod, "no_binding_anchor"), 0L)
  expect_equal(
    seam_share_at(out_prod, "P", 1900L),
    (0.6 * 100 / 200) / (0.6 * 100 / 200 + 0.4),
    tolerance = 1e-12
  )
})

test_that("seam partial overrides, level-scoped overrides, per-item extent, and provenance carry work", {
  # Two levels in one container; seam overrides only level 1.
  sh_l1 <- seam_shares(
    c("P", "Q", "P", "Q"),
    c(1901L, 1901L, 1902L, 1902L),
    c(0.5, 0.5, 0.6, 0.4)
  ) |>
    dplyr::mutate(
      polity_code = "ESP-1800-2025",
      source = "src_l1",
      tier = 1L,
      value = 100,
      value_flag = "clean"
    ) |>
    dplyr::select(-area_code)
  sh_l2 <- sh_l1 |>
    dplyr::mutate(level = 2L, source = "src_l2")
  sh <- dplyr::bind_rows(sh_l1, sh_l2)

  ex_l1 <- seam_extent(
    rep(c("P", "Q"), each = 3L),
    rep(1900:1902, times = 2L),
    c(100, 150, 200, 100, 100, 100)
  ) |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-area_code)
  ex <- dplyr::bind_rows(ex_l1, dplyr::mutate(ex_l1, level = 2L))

  # Legacy area_code seam promotes via t0 year onto polity_code shares.
  seam_leg <- tibble::tibble(
    area_code = 203L,
    level = 1L,
    item_prod_code = 15L,
    t0 = 1902L
  )
  out <- whep::backcast_admin_shares(sh, ex, seam = seam_leg)

  # Level 1 back-cast supersedes 1901; level 2 keeps 1901 observed.
  l1_1901 <- dplyr::filter(out$shares, level == 1L, year == 1901L)
  l2_1901 <- dplyr::filter(out$shares, level == 2L, year == 1901L)
  expect_equal(unique(l1_1901$treatment), "backcast_t0_geometry")
  expect_equal(unique(l2_1901$treatment), "observed")
  expect_equal(unique(l1_1901$source), "src_l1")
  expect_equal(unique(l1_1901$tier), 1L)
  expect_true(all(is.na(l1_1901$value)))
  expect_true(all(is.na(l1_1901$value_flag)))
  expect_true(all(is.na(l1_1901$treatment_year)))

  # Restricted provenance propagates from seam input as well.
  mark_res <- function(df) {
    attr(df, "whep_access") <- "restricted"
    whep::whep_carry_access(df)
  }
  out_res <- whep::backcast_admin_shares(sh, ex, seam = mark_res(seam_leg))
  expect_identical(whep::whep_data_access(out_res$shares), "restricted")

  # Per-item extent modulates each item on its own extent trajectory.
  sh_2i <- dplyr::bind_rows(
    seam_shares(c("P", "Q"), rep(1902L, 2L), c(0.5, 0.5)),
    seam_shares(c("P", "Q"), rep(1902L, 2L), c(0.5, 0.5)) |>
      dplyr::mutate(item_prod_code = 44L)
  )
  ex_2i <- dplyr::bind_rows(
    seam_extent(
      rep(c("P", "Q"), each = 3L),
      rep(1900:1902, times = 2L),
      c(50, 75, 100, 100, 100, 100)
    ) |>
      dplyr::mutate(item_prod_code = 15L),
    seam_extent(
      rep(c("P", "Q"), each = 3L),
      rep(1900:1902, times = 2L),
      c(200, 150, 100, 100, 100, 100)
    ) |>
      dplyr::mutate(item_prod_code = 44L)
  )
  out_2i <- whep::backcast_admin_shares(sh_2i, ex_2i)
  p_15 <- dplyr::filter(
    out_2i$shares,
    item_prod_code == 15L,
    level_polity_code == "P",
    year == 1900L
  )$share
  p_44 <- dplyr::filter(
    out_2i$shares,
    item_prod_code == 44L,
    level_polity_code == "P",
    year == 1900L
  )$share
  expect_equal(p_15, 1 / 3, tolerance = 1e-12)
  expect_equal(p_44, 2 / 3, tolerance = 1e-12)
})

test_that("backcast_admin_shares aborts on malformed seam, settings, and columns", {
  sh <- seam_shares(c("P", "Q"), rep(1902L, 2L), c(0.6, 0.4))
  ex <- seam_extent(
    rep(c("P", "Q"), each = 3L),
    rep(1900:1902, times = 2L),
    rep(100, 6L)
  )

  expect_error(
    whep::backcast_admin_shares(sh, ex, binding_indicator = c("a", "b")),
    "single string"
  )
  expect_error(
    whep::backcast_admin_shares(sh, ex, settings = 42),
    "named list"
  )
  expect_error(
    whep::backcast_admin_shares(
      dplyr::mutate(sh, gap_rule = "refuse_interior"),
      ex
    ),
    "gap_rule"
  )
  expect_error(
    whep::backcast_admin_shares(
      dplyr::mutate(sh, extent_basis = "cropland_ha"),
      ex
    ),
    "extent_basis"
  )
  expect_error(
    whep::backcast_admin_shares(dplyr::select(sh, -share), ex),
    "share"
  )
  expect_error(
    whep::backcast_admin_shares(sh, dplyr::select(ex, -extent_ha)),
    "extent_ha"
  )
  expect_error(
    whep::backcast_admin_shares(
      sh,
      ex,
      seam = tibble::tibble(area_code = 920L, item_prod_code = 15L)
    ),
    "t0"
  )
  expect_error(
    whep::backcast_admin_shares(
      sh,
      ex,
      seam = tibble::tibble(
        area_code = c(920L, 920L),
        item_prod_code = c(15L, 15L),
        t0 = c(1901L, 1902L)
      )
    ),
    "more than one"
  )
})

test_that("backcast_admin_shares satisfies scale, common-factor, and row-order invariances", {
  sh <- seam_shares(c("U1", "U2", "U3"), rep(1905L, 3L), c(0.5, 0.3, 0.2))
  ex <- seam_extent(
    rep(c("U1", "U2", "U3"), each = 6L),
    rep(1900:1905, times = 3L),
    c(
      100,
      120,
      140,
      160,
      180,
      200,
      300,
      280,
      260,
      240,
      220,
      200,
      150,
      160,
      155,
      170,
      165,
      180
    )
  )
  base <- whep::backcast_admin_shares(sh, ex)

  # 1. Per-unit multiplicative scaling E_u(t) -> c_u * E_u(t) cancels in
  # E_u(t) / E_u(t0) and leaves every share invariant.
  ex_unit_scaled <- ex |>
    dplyr::mutate(
      extent_ha = extent_ha *
        dplyr::case_when(
          level_polity_code == "U1" ~ 3.7,
          level_polity_code == "U2" ~ 0.13,
          .default = 11.2
        )
    )
  out_us <- whep::backcast_admin_shares(sh, ex_unit_scaled)
  expect_equal(out_us$shares$share, base$shares$share, tolerance = 1e-12)

  # 2. Per-year common-factor scaling E_u(t) -> k_t * E_u(t) cancels in the
  # per-year renormalisation and leaves every share invariant.
  ex_yr_scaled <- ex |>
    dplyr::mutate(
      extent_ha = extent_ha * (1 + 0.05 * (year - 1900L))
    )
  out_ys <- whep::backcast_admin_shares(sh, ex_yr_scaled)
  expect_equal(out_ys$shares$share, base$shares$share, tolerance = 1e-12)

  # 3. Row-order permutation invariance.
  sh_rev <- sh[rev(seq_len(nrow(sh))), ]
  ex_rev <- ex[rev(seq_len(nrow(ex))), ]
  out_rev <- whep::backcast_admin_shares(sh_rev, ex_rev)
  expect_equal(out_rev$shares, base$shares, tolerance = 1e-12)
  expect_equal(out_rev$counters, base$counters)
})

# --- Regression tests for edge-case bugs --------------------------------------

test_that("aggregate_unit_extent with residual_code handles 0-row units cleanly", {
  grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~level_polity_code, ~level, ~cell_area_frac,
    10.25, 40.25, "ESP-1800-2025", "A1",               1L,     0.6
  )
  cfrac <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    10.25, 40.25, "ESP-1800-2025", 1.0,
    99.25, 40.25, "ESP-1800-2025", 1.0
  )
  cells <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
    10.25, 40.25, 1900L, 1000
  )
  disjoint <- dplyr::mutate(cells, lon = 99.25)

  for (res in list(
    expect_no_warning(whep::aggregate_unit_extent(
      cells[0, ],
      grid,
      "cropland_ha",
      container_frac = cfrac,
      residual_code = "RES"
    )),
    expect_no_warning(whep::aggregate_unit_extent(
      cells,
      grid[0, ],
      "cropland_ha",
      container_frac = cfrac,
      residual_code = "RES"
    )),
    expect_no_warning(whep::aggregate_unit_extent(
      disjoint,
      grid,
      "cropland_ha",
      container_frac = cfrac,
      residual_code = "RES"
    ))
  )) {
    expect_equal(nrow(res), 0L)
    expect_true(is.integer(res$level))
    expect_named(
      res,
      c(
        "polity_code",
        "level_polity_code",
        "level",
        "year",
        "extent_ha",
        "extent_basis"
      )
    )
  }
})

test_that("aggregate_unit_extent aborts on duplicate quantity names per key", {
  grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~level_polity_code, ~level, ~cell_area_frac,
    10.25, 40.25, "ESP-1800-2025", "A1",               1L,     1.0
  )
  cells <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha, ~pasture_ha,
    10.25, 40.25, 1900L, 1000,         400
  )

  expect_error(
    whep::aggregate_unit_extent(
      cells,
      grid,
      c("cropland_ha", "cropland_ha")
    ),
    "cropland_ha"
  )
  expect_error(
    whep::aggregate_unit_extent(
      cells,
      grid,
      c("cropland_ha", "pasture_ha", "cropland_ha")
    ),
    "cropland_ha"
  )
  expect_error(
    whep::aggregate_unit_extent(
      cells,
      grid,
      tibble::tribble(
        ~quantity,     ~weight,
        "cropland_ha", 0.5,
        "cropland_ha", 0.5
      )
    ),
    "cropland_ha"
  )
  expect_error(
    whep::aggregate_unit_extent(
      cells,
      grid,
      tibble::tribble(
        ~species_group, ~quantity,     ~weight,
        "pigs",         "cropland_ha", 0.4,
        "pigs",         "cropland_ha", 0.6,
        "other",        "pasture_ha",  1.0
      ),
      extent_by = "species_group"
    ),
    "cropland_ha"
  )

  # Same column across distinct lookup keys stays valid.
  ok_lkp <- tibble::tribble(
    ~species_group, ~quantity,     ~weight,
    "pigs",         "cropland_ha", 1.0,
    "other",        "cropland_ha", 0.5
  )
  out_ok <- whep::aggregate_unit_extent(
    cells,
    grid,
    ok_lkp,
    extent_by = "species_group"
  )
  expect_equal(nrow(out_ok), 2L)
})

test_that("post-seam extent jump for one item does not refuse an earlier-t0 item", {
  # Container-unit extent (no item_prod_code) shared by two items with
  # different seams: item 15 has t0 = 1902, item 44 has t0 = 1905.
  sh <- dplyr::bind_rows(
    seam_shares(c("P", "Q"), rep(1902L, 2L), c(0.6, 0.4)),
    seam_shares(c("P", "Q"), rep(1905L, 2L), c(0.7, 0.3)) |>
      dplyr::mutate(item_prod_code = 44L)
  )

  # Collapse in 1904 lies strictly after item 15's seam (1902) and inside
  # item 44's back-cast window (<= 1905).
  ex_late <- seam_extent(
    rep(c("P", "Q"), each = 6L),
    rep(1900:1905, times = 2L),
    c(1000, 1010, 1020, 1030, 5, 1040, rep(100, 6L))
  )
  out <- whep::backcast_admin_shares(sh, ex_late)

  back_15 <- dplyr::filter(
    out$shares,
    item_prod_code == 15L,
    treatment == "backcast_t0_geometry"
  )
  back_44 <- dplyr::filter(
    out$shares,
    item_prod_code == 44L,
    treatment == "backcast_t0_geometry"
  )
  expect_equal(nrow(back_15), 4L)
  expect_equal(nrow(back_44), 0L)
  expect_gt(seam_count(out, "extent_jump_refused"), 0L)
  expect_equal(
    dplyr::filter(
      back_15,
      level_polity_code == "P",
      year == 1900L
    )$share,
    (0.6 * 1000 / 1020) / (0.6 * 1000 / 1020 + 0.4),
    tolerance = 1e-12
  )

  # With repair = TRUE on an unrepairable two-year collapse in 1903-1904,
  # item 15 (t0 = 1902) still back-casts while item 44 (t0 = 1905) is refused.
  ex_unrep <- seam_extent(
    rep(c("P", "Q"), each = 6L),
    rep(1900:1905, times = 2L),
    c(1000, 1010, 1020, 5, 5, 1040, rep(100, 6L))
  )
  out_rep <- whep::backcast_admin_shares(
    sh,
    ex_unrep,
    settings = list(repair = TRUE)
  )
  expect_equal(
    nrow(dplyr::filter(
      out_rep$shares,
      item_prod_code == 15L,
      treatment == "backcast_t0_geometry"
    )),
    4L
  )
  expect_equal(
    nrow(dplyr::filter(
      out_rep$shares,
      item_prod_code == 44L,
      treatment == "backcast_t0_geometry"
    )),
    0L
  )

  # A collapse at 1902 (on item 15's seam) refuses BOTH items.
  ex_at_seam <- seam_extent(
    rep(c("P", "Q"), each = 6L),
    rep(1900:1905, times = 2L),
    c(1000, 1010, 5, 1030, 1040, 1050, rep(100, 6L))
  )
  out_both <- whep::backcast_admin_shares(sh, ex_at_seam)
  expect_equal(
    nrow(dplyr::filter(out_both$shares, treatment == "backcast_t0_geometry")),
    0L
  )

  # Direct call to .backcast_refuse_flagged ignores flags strictly after t0.
  t0_only_15 <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = 15L,
    .t0 = 1902L
  )
  flags_post <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level_polity_code = "P",
    level = 1L,
    year = 1904L,
    prev_value = 1030,
    value = 5,
    ratio = 5 / 1030,
    allowlisted = FALSE
  )
  direct_res <- whep:::.backcast_refuse_flagged(
    ex_late,
    flags_post,
    t0_only_15,
    "not repaired"
  )
  expect_equal(nrow(direct_res$t0), 1L)
  expect_equal(nrow(direct_res$diag), 0L)
})
