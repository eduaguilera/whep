# Tests for R/admin_shares_gate.R (plan T29, the seam gate).
#
# T29b adds the tier-B basis, and the hold-out leg that stands in where
# tier B is vacuous. Its evidence is the two-history fixture below: one
# panel, two extent proxies with opposite per-unit trends, which tier B
# scores identically and the hold-out separates.
#
# Fixtures: `helper_seam_1890.R` (T28's three-unit reduction fixture,
# t0 = 1900) drives the identity, agnosticism and no-op legs. Tier B's
# container gate is a proportion test, and a three-unit container is
# below the count at which it can be pronounced on at all (see the
# `min_gated` test), so the pass/fail discrimination is shown on a wider
# reduction fixture built here to the same rule: shares EXACTLY
# proportional to the unit extents in every year.

# --- shared fixture builders --------------------------------------------------

gate_seams <- function(
  seam_year = 1900L,
  seam_kind = "start",
  area_code = 910L,
  item_prod_code = 15L
) {
  tibble::tibble(
    area_code = as.integer(area_code),
    level = 1L,
    item_prod_code = as.integer(item_prod_code),
    seam_year = as.integer(seam_year),
    seam_kind = seam_kind,
    previous_year = NA_integer_,
    value_from = NA_character_,
    value_to = "fixture"
  )
}

# The T28 back-cast of the 1890 helper: three units, observed from 1900,
# back-cast over 1890:1899.
gate_backcast_1890 <- function(seam = NULL) {
  if (is.null(seam)) {
    return(gate_backcast_1890_shared())
  }
  gate_backcast_1890_build(seam)
}

gate_backcast_1890_build <- function(seam = NULL) {
  whep::backcast_admin_shares(
    .seam1890_shares(),
    .seam1890_extent(),
    seam = seam
  )$shares
}

# The default back-cast is built ONCE per file and handed out to the ~35 tests
# that read it (whep#1349): each build is ~0.15 s of dplyr overhead on 63 rows.
# Sharing cannot leak a mutation between tests: the value is a plain tibble,
# not a data.table, so a test that edits it edits its own copy. The last test
# in this file rebuilds it and asserts the shared copy is still identical.
gate_cache <- new.env(parent = emptyenv())
gate_cache$trend <- list()

gate_backcast_1890_shared <- function() {
  if (is.null(gate_cache$backcast_1890)) {
    gate_cache$backcast_1890 <- gate_backcast_1890_build()
  }
  gate_cache$backcast_1890
}

# A wide reduction fixture: `units` units over `years`, extents on a
# five-year cycle with a per-unit phase, and shares that are exactly the
# extent shares in every year -- so the back-cast a real run would
# produce is the LUH2 share vector itself and the seam is invisible by
# construction.
gate_wide_shares <- function(
  units = 12L,
  years = 1890:1930,
  t0 = 1900L,
  amplitude = 0.08,
  area_code = 700L
) {
  grid <- tidyr::expand_grid(unit = seq_len(units), year = years) |>
    dplyr::mutate(
      extent_ha = (100 + 20 * unit) *
        (1 + amplitude * sin(2 * pi * year / 5 + unit))
    ) |>
    dplyr::mutate(share = extent_ha / sum(extent_ha), .by = year)
  tibble::tibble(
    area_code = as.integer(area_code),
    level = 1L,
    item_prod_code = 15L,
    level_polity_code = sprintf("U%02d", grid$unit),
    year = as.integer(grid$year),
    share = grid$share,
    treatment = dplyr::if_else(
      grid$year < t0,
      "backcast_t0_geometry",
      "observed"
    )
  )
}

# The two-history fixture (T29b). One panel, two extent proxies with
# EQUAL AND OPPOSITE per-unit trends, so back-casting the same
# observations under each gives two materially different histories. It is
# the reduction fixture above with two things added that a real series
# has and it did not: noise, and a proxy that can be wrong.
#
# `slope` runs from -trend to +trend across the units, so unit 1's extent
# falls as fast under the first table as it rises under the second.
gate_trend_extent <- function(
  sign = 1,
  units = 12L,
  years = 1890:1930,
  trend = 0.035,
  area_code = 700L
) {
  grid <- tidyr::expand_grid(unit = seq_len(units), year = years)
  slope <- seq(-trend, trend, length.out = units)
  tibble::tibble(
    area_code = as.integer(area_code),
    level_polity_code = sprintf("U%02d", grid$unit),
    level = 1L,
    year = as.integer(grid$year),
    extent_ha = (100 + 20 * grid$unit) *
      exp(sign * slope[grid$unit] * (grid$year - min(years))),
    extent_basis = "cropland_ha"
  )
}

# Observations from `t0` on: the extent shares of whichever table is
# passed, times iid lognormal noise. The noise is drawn at
# `log_sd / sqrt(2)` so that the CONSECUTIVE log-ratios -- the quantity
# both tier B and the hold-out are scored against -- have a log-sd of
# about `log_sd`, which is what the fixture is specified by.
gate_noisy_observed <- function(extent, t0 = 1900L, log_sd = 0.15, seed = 1L) {
  set.seed(seed)
  extent |>
    dplyr::filter(year >= t0) |>
    dplyr::mutate(
      weight = extent_ha *
        exp(stats::rnorm(dplyr::n(), sd = log_sd / sqrt(2)))
    ) |>
    dplyr::mutate(share = weight / sum(weight), .by = year) |>
    dplyr::mutate(
      item_prod_code = 15L,
      indicator_used = "area_harvested",
      treatment_year = "observed",
      value = weight
    ) |>
    dplyr::select(
      "area_code",
      "level",
      "item_prod_code",
      "indicator_used",
      "level_polity_code",
      "year",
      "share",
      "value",
      "treatment_year"
    )
}

# The back-cast of that panel under one of the two proxies. The hold-out
# tests rebuild the same right/wrong pair, so each distinct pair of inputs is
# back-cast once per file: keyed on the inputs' content hash, a call with any
# different extent or observation still runs the back-cast afresh.
gate_trend_backcast <- function(extent, observed) {
  key <- rlang::hash(list(extent, observed))
  if (is.null(gate_cache$trend[[key]])) {
    gate_cache$trend[[key]] <- whep::backcast_admin_shares(
      observed,
      extent
    )$shares
  }
  gate_cache$trend[[key]]
}

# Push every odd unit's pre-seam share down by `factor` and renormalise,
# which is a step of that size at the seam and nowhere else.
gate_inject_step <- function(shares, t0 = 1900L, factor = 1.3) {
  shares |>
    dplyr::mutate(
      share = dplyr::if_else(
        year < t0 & (as.integer(sub("U", "", level_polity_code)) %% 2L) == 1L,
        share / factor,
        share
      )
    ) |>
    dplyr::mutate(
      share = share / sum(share),
      .by = c("area_code", "level", "item_prod_code", "year")
    )
}

# A tiny crop-level cell table in the engine's output shape: one
# container, one crop, `n_cells` cells whose areas grow smoothly, so
# every cell's share of the national total is near-constant.
gate_cells <- function(
  years = 1898:1901,
  n_cells = 6L,
  area_code = 910L,
  regime = NULL
) {
  grid <- tidyr::expand_grid(cell = seq_len(n_cells), year = years) |>
    dplyr::mutate(
      lon = 10.25 + 0.5 * (cell - 1L),
      lat = 40.25,
      rainfed_ha = 1000 * cell * (1 + 0.01 * (year - min(years))),
      irrigated_ha = 0
    )
  out <- tibble::tibble(
    lon = grid$lon,
    lat = grid$lat,
    year = as.integer(grid$year),
    area_code = as.integer(area_code),
    crop_name = "wheat",
    rainfed_ha = grid$rainfed_ha,
    irrigated_ha = grid$irrigated_ha
  )
  if (is.null(regime)) {
    return(out)
  }
  dplyr::mutate(out, regime = regime(grid$cell, grid$year))
}

# --- tolerances ---------------------------------------------------------------

test_that("tolerances carry the plan's numbers and derive the rest", {
  tol <- whep::seam_gate_tolerances()

  expect_equal(tol$identity_rel, 1e-8)
  expect_equal(tol$reference_quantile, 0.95)
  expect_equal(tol$null_rate, 0.05)
  expect_equal(tol$binomial_sigma, 2)
  expect_equal(tol$cell_min_ha, 100)
  expect_equal(tol$cell_excess, 0.01)
  expect_equal(tol$cell_ratio_bounds, c(0.55, 1.6))
  expect_equal(tol$holdout_k, 10L)

  expect_error(whep::seam_gate_tolerances(holdout_k = 0), "whole number")
  expect_error(whep::seam_gate_tolerances(holdout_k = 2.5), "whole number")
})

test_that("min_gated is the count below which one pair cannot pass", {
  tol <- whep::seam_gate_tolerances()
  n <- seq_len(10L)
  band <- tol$null_rate +
    tol$binomial_sigma * sqrt(tol$null_rate * (1 - tol$null_rate) / n)

  # Below min_gated a single exceeding pair is over the band by
  # arithmetic; from min_gated on it is not.
  expect_true(all((1 / n > band)[n < tol$min_gated]))
  expect_true(all((1 / n <= band)[n >= tol$min_gated]))
  expect_equal(tol$min_gated, 4L)

  # It follows the band rather than being pinned to it.
  wider <- whep::seam_gate_tolerances(binomial_sigma = 4)
  expect_lt(wider$min_gated, tol$min_gated)
})

test_that("tolerances round-trip through seam_gate", {
  tol <- whep::seam_gate_tolerances(identity_rel = 1e-3, cell_excess = 0.2)
  shares <- gate_backcast_1890()

  # The list a caller gets back is accepted unchanged, derived members
  # included, and is not silently replaced by the defaults.
  out <- whep::seam_gate(shares, gate_seams(), tolerances = tol)
  expect_type(out$verdict, "logical")
  expect_setequal(
    names(out$verdict),
    c("tier_a", "tier_b", "tier_b_holdout", "tier_c", "overall")
  )

  expect_error(
    whep::seam_gate(shares, gate_seams(), tolerances = list(nonsense = 1)),
    "unknown element"
  )
  expect_error(
    whep::seam_gate_tolerances(reference_quantile = 1),
    "strictly in"
  )
  expect_error(
    whep::seam_gate_tolerances(cell_ratio_bounds = c(2, 1)),
    "low then high"
  )
})

test_that("a tightened identity tolerance is the one that decides", {
  shares <- gate_backcast_1890() |>
    dplyr::mutate(
      share = dplyr::if_else(
        year == 1900L & level_polity_code == "S1",
        share * (1 + 1e-6),
        share
      )
    )

  loose <- whep::seam_gate(
    shares,
    gate_seams(),
    tolerances = whep::seam_gate_tolerances(identity_rel = 1e-3)
  )
  tight <- whep::seam_gate(
    shares,
    gate_seams(),
    tolerances = whep::seam_gate_tolerances(identity_rel = 1e-12)
  )

  expect_true(loose$tier_a$pass)
  expect_false(tight$tier_a$pass)
  expect_equal(tight$tier_a$reason, "anchor_shares_not_unit_sum")
})

# --- tier A -------------------------------------------------------------------

test_that("tier A passes the 1890 back-cast at its anchor", {
  out <- whep::seam_gate(gate_backcast_1890(), gate_seams())

  expect_equal(nrow(out$tier_a), 1L)
  expect_true(out$tier_a$pass)
  expect_equal(out$tier_a$t0, .seam1890_first_observed())
  expect_equal(out$tier_a$n_units, 3L)
  expect_equal(out$tier_a$n_observed, 3L)
  expect_equal(out$tier_a$share_sum, 1, tolerance = 1e-12)
  expect_equal(out$tier_a$reason, "")
  # The helper's rows carry `value`, so the share column is checked
  # against the reported value and not only against itself.
  expect_equal(out$tier_a$basis, "value")
  expect_equal(out$tier_a$max_rel_diff, 0, tolerance = 1e-8)
  expect_true(out$tier_a$matches_seam_start)
})

test_that("tier A falls back to the share column with no value", {
  shares <- dplyr::select(gate_backcast_1890(), -"value")
  out <- whep::seam_gate(shares, gate_seams())

  expect_equal(out$tier_a$basis, "share_only")
  expect_true(is.na(out$tier_a$max_rel_diff))
  expect_true(out$tier_a$pass)
})

test_that("tier A fails a share that disagrees with its own value", {
  shares <- gate_backcast_1890() |>
    dplyr::mutate(
      share = dplyr::if_else(
        year == 1900L & level_polity_code == "S1",
        share + 0.05,
        share
      ),
      share = dplyr::if_else(
        year == 1900L & level_polity_code == "S2",
        share - 0.05,
        share
      )
    )
  out <- whep::seam_gate(shares, gate_seams())

  # The unit total is untouched, so only the value comparison can catch
  # this one.
  expect_equal(out$tier_a$share_sum, 1, tolerance = 1e-12)
  expect_false(out$tier_a$pass)
  expect_equal(out$tier_a$reason, "anchor_share_disagrees_with_value")
})

test_that("tier A reports an anchor that is not the seam list's start", {
  out <- whep::seam_gate(gate_backcast_1890(), gate_seams(seam_year = 1899L))

  expect_false(out$tier_a$matches_seam_start)
  expect_false(out$tier_a$pass)
  expect_equal(out$tier_a$reason, "anchor_not_seam_start")
})

test_that("tier A fails a back-cast row standing at the anchor", {
  # The identity tier exists to refuse exactly this: the anchor is the
  # first year carrying an observation, so a unit whose statistics begin
  # later leaves a reconstructed row beside the observed ones at `t0`.
  # `.backcast_produced_rows()` labels such a row
  # "backcast_t0_geometry", which is what is injected here.
  shares <- gate_backcast_1890() |>
    dplyr::mutate(
      treatment = dplyr::if_else(
        year == .seam1890_first_observed() & level_polity_code == "S1",
        "backcast_t0_geometry",
        treatment
      )
    )
  out <- whep::seam_gate(shares, gate_seams())

  # Only `treatment` moved, so every other tier-A check still passes and
  # the observed-row check is the only thing that can fail this.
  expect_equal(out$tier_a$t0, .seam1890_first_observed())
  expect_equal(out$tier_a$share_sum, 1, tolerance = 1e-12)
  expect_equal(out$tier_a$max_rel_diff, 0, tolerance = 1e-8)
  expect_true(out$tier_a$matches_seam_start)

  expect_equal(out$tier_a$n_units, 3L)
  expect_equal(out$tier_a$n_observed, 2L)
  expect_false(out$tier_a$pass)
  expect_equal(out$tier_a$reason, "anchor_row_not_observed")
  expect_false(out$verdict[["tier_a"]])
  expect_false(out$verdict[["overall"]])
})

test_that("a series with no observed row is a row, not a silence", {
  # There is no anchor, so every anchor measurement is `NA` -- but the
  # series still gets a row. A series that never reached the tier at all
  # is the one state a table of tier-A rows cannot otherwise show, and
  # it is what a mislabelled `treatment` column produces.
  shares <- dplyr::mutate(gate_backcast_1890(), treatment = "luh2_clamped")
  out <- whep::seam_gate(shares, gate_seams())

  expect_equal(nrow(out$tier_a), 1L)
  expect_equal(out$tier_a$reason, "no_observed_anchor")
  expect_true(is.na(out$tier_a$pass))
  expect_true(is.na(out$tier_a$t0))
  expect_true(is.na(out$tier_a$share_sum))
  expect_true(is.na(out$tier_a$basis))
  expect_true(is.na(out$verdict[["tier_a"]]))
})

test_that("a passing tier C does not certify an unanchored table", {
  # Tier C is keyed on (container, seam year) and carries no item, so it
  # cannot stand in for a series. With nothing observed, tier A, tier B
  # and the hold-out all judge nothing, and a run no tier judged is
  # uncertified rather than passed.
  shares <- dplyr::mutate(gate_backcast_1890(), treatment = "luh2_clamped")
  expect_message(
    out <- whep::seam_gate(shares, gate_seams(), cells = gate_cells()),
    "Coverage: 0 of 1"
  )

  expect_true(out$verdict[["tier_c"]])
  expect_true(is.na(out$verdict[["overall"]]))
})

test_that("a series no seam names is reported ungated, never passed", {
  # An empty seam list gates nothing at all, and a gate that was handed
  # nothing to check must not read as a pass.
  out <- whep::seam_gate(gate_backcast_1890(), gate_seams()[0, ])

  expect_equal(nrow(out$tier_a), 1L)
  expect_equal(out$tier_a$reason, "no_start_seam")
  expect_true(is.na(out$tier_a$pass))
  expect_true(is.na(out$verdict[["tier_a"]]))
  expect_true(is.na(out$verdict[["overall"]]))
  # The identity numbers are still measured and still reported: what is
  # withheld is the verdict, not the evidence.
  expect_equal(out$tier_a$share_sum, 1, tolerance = 1e-12)
  expect_equal(out$tier_a$n_observed, 3L)
})

test_that("tier A withholds a pass where only a non-start seam names it", {
  # Tier A's one seam-derived check is that `t0` is the year the
  # `"start"` seam names, so a series with no `"start"` seam has that
  # check withheld, not satisfied. Deciding "gated" on "some seam names
  # the series" while checking "a start seam names the series" is what
  # let a source switch certify an anchor nothing had looked at.
  out <- whep::seam_gate(
    gate_backcast_1890(),
    gate_seams(seam_kind = "source_switch")
  )

  expect_true(is.na(out$tier_a$seam_start_year))
  expect_true(is.na(out$tier_a$matches_seam_start))
  expect_equal(out$tier_a$reason, "no_start_seam")
  expect_true(is.na(out$tier_a$pass))
  # The identity numbers are still measured and still reported.
  expect_equal(out$tier_a$share_sum, 1, tolerance = 1e-12)
  expect_equal(out$tier_a$n_observed, 3L)

  # The seam it does carry is tier B's, and the year before `t0` is a
  # back-cast row, so tier B is vacuous here too: nothing anywhere
  # judged this series, and the gate must not read as a pass.
  expect_true(all(out$tier_b$basis == "vacuous_by_construction"))
  expect_true(is.na(out$verdict[["tier_a"]]))
  expect_true(is.na(out$verdict[["overall"]]))
})

test_that("a non-start seam tier B can judge does gate its series", {
  # The mirror of the test above, and the reason tier A's withheld pass
  # is not a failure: where the seam lands between two observations,
  # tier B judges the series and the run is certifiable on that.
  out <- whep::seam_gate(
    gate_wide_shares(),
    gate_seams(seam_year = 1910L, seam_kind = "source_switch", area_code = 700L)
  )

  expect_equal(out$tier_a$reason, "no_start_seam")
  expect_true(is.na(out$tier_a$pass))
  expect_true(all(out$tier_b$basis == "observed_both_sides"))
  expect_true(out$verdict[["tier_b"]])
  expect_true(out$verdict[["overall"]])
})

test_that("an ungated series never hides an identity failure", {
  broken <- gate_backcast_1890() |>
    dplyr::mutate(
      share = dplyr::if_else(
        year == .seam1890_first_observed() & level_polity_code == "S1",
        share + 0.05,
        share
      )
    )
  out <- whep::seam_gate(broken, gate_seams()[0, ])

  expect_equal(out$tier_a$reason, "anchor_shares_not_unit_sum")
  expect_false(out$tier_a$pass)
  expect_false(out$verdict[["overall"]])
})

test_that("one gated series does not certify an ungated sibling", {
  two <- dplyr::bind_rows(
    gate_backcast_1890(),
    dplyr::mutate(gate_backcast_1890(), item_prod_code = 44L)
  )
  expect_message(out <- whep::seam_gate(two, gate_seams()), "Coverage: 1 of 2")

  expect_equal(nrow(out$tier_a), 2L)
  gated <- dplyr::filter(out$tier_a, item_prod_code == 15L)
  ungated <- dplyr::filter(out$tier_a, item_prod_code == 44L)
  expect_true(gated$pass)
  expect_equal(gated$reason, "")
  expect_true(is.na(ungated$pass))
  expect_equal(ungated$reason, "no_start_seam")

  # Tier A passed everything it judged, so its own verdict is TRUE --
  # and `overall` is still withheld, because one of the two series was
  # judged by nothing.
  expect_true(out$verdict[["tier_a"]])
  expect_true(is.na(out$verdict[["overall"]]))
})

test_that("the series key is compared by value, not by how it prints", {
  # `as.character(1e5)` is "1e+05" and `as.character(100000L)` is
  # "100000", so a key compared as formatted text disagrees with the
  # same key compared by a join. Whichever side carries the double, it
  # is one series and the gate must judge it.
  shares <- dplyr::mutate(gate_backcast_1890(), area_code = 1e5)
  seams <- gate_seams(area_code = 100000L)
  expect_false(identical(
    as.character(unique(shares$area_code)),
    as.character(unique(seams$area_code))
  ))

  out <- whep::seam_gate(shares, seams)
  expect_equal(out$tier_a$seam_start_year, .seam1890_first_observed())
  expect_true(out$tier_a$matches_seam_start)
  expect_equal(out$tier_a$reason, "")
  expect_true(out$tier_a$pass)
  expect_true(out$verdict[["overall"]])

  # The mirror image: the double on the seam side instead.
  mirrored <- whep::seam_gate(
    dplyr::mutate(gate_backcast_1890(), area_code = 100000L),
    dplyr::mutate(gate_seams(), area_code = 1e5)
  )
  expect_equal(mirrored$tier_a$reason, "")
  expect_true(mirrored$tier_a$pass)
})

# --- tier B -------------------------------------------------------------------

test_that("a start seam is reported vacuous, never passed", {
  # `s_u(t0 - 1)` here is the back-cast's own output, so the pair scores
  # one year of smooth extent change against a reference built from
  # observed year-to-year moves. It is a comparison the tier cannot
  # fail, and the numbers are reported saying so rather than as a pass.
  shares <- gate_wide_shares()
  out <- whep::seam_gate(shares, gate_seams(area_code = 700L))

  gate <- dplyr::distinct(
    out$tier_b,
    basis,
    n_gated,
    n_beyond,
    frac_beyond,
    threshold,
    gate_status,
    pass
  )
  expect_equal(nrow(gate), 1L)
  expect_equal(gate$basis, "vacuous_by_construction")
  expect_equal(gate$gate_status, "vacuous_by_construction")
  expect_equal(gate$n_gated, 12L)
  expect_true(all(out$tier_b$status == "gated"))
  # The numbers are still there, and they are the numbers that used to
  # decide: comfortably inside the band.
  expect_lt(gate$frac_beyond, gate$threshold)
  expect_true(is.na(gate$pass))
  expect_true(is.na(out$verdict[["tier_b"]]))
})

test_that("the pure-LUH2 reduction passes tier B at an observed seam", {
  # Every year observed, so a source switch mid-record has an
  # observation on both sides and the tier means what it says.
  shares <- gate_wide_shares(t0 = 1890L)
  out <- whep::seam_gate(
    shares,
    gate_seams(1902L, "source_switch", area_code = 700L)
  )

  gate <- dplyr::distinct(
    out$tier_b,
    basis,
    n_gated,
    n_beyond,
    frac_beyond,
    threshold,
    gate_status,
    pass
  )
  expect_equal(nrow(gate), 1L)
  expect_equal(gate$basis, "observed_both_sides")
  expect_equal(gate$n_gated, 12L)
  expect_equal(gate$gate_status, "gated")
  expect_lt(gate$frac_beyond, gate$threshold)
  expect_true(gate$pass)
  expect_true(out$verdict[["tier_b"]])
  expect_true(all(out$tier_b$status == "gated"))
})

test_that("an injected 30% step at an observed seam fails tier B", {
  shares <- gate_inject_step(gate_wide_shares(t0 = 1890L), t0 = 1902L)
  seams <- gate_seams(1902L, "source_switch", area_code = 700L)
  out <- whep::seam_gate(shares, seams)

  gate <- dplyr::distinct(
    out$tier_b,
    basis,
    n_gated,
    n_beyond,
    frac_beyond,
    threshold,
    pass
  )
  expect_equal(gate$basis, "observed_both_sides")
  expect_equal(gate$n_gated, 12L)
  expect_false(gate$pass)
  expect_gt(gate$frac_beyond, gate$threshold)
  expect_false(out$verdict[["tier_b"]])

  # Half the container's mass moves at the seam, so the renormalisation
  # puts an opposite step of about log(1.3) - log(S) on the units that
  # were not pushed: the injection is a change of SHAPE and every unit
  # feels it. Which units end up beyond the quantile therefore depends
  # on each unit's own phase, and the evidence is the container rate,
  # not the identity of the movers.
  expect_equal(gate$n_beyond, 8L)
  expect_equal(gate$frac_beyond, 8 / 12)
  expect_gt(max(out$tier_b$log_ratio), 0.2)
  expect_lt(unique(out$tier_b$q_reference), 0.15)

  # Nothing else moved: the same fixture without the injection passes.
  clean <- whep::seam_gate(gate_wide_shares(t0 = 1890L), seams)
  expect_true(unique(clean$tier_b$pass))
})

test_that("a three-unit container is reported, not pronounced on", {
  # A source switch inside the observed run, so the pair is real and the
  # only thing stopping a verdict is how few pairs there are.
  out <- whep::seam_gate(
    gate_backcast_1890(),
    gate_seams(1905L, "source_switch")
  )

  expect_equal(nrow(out$tier_b), 3L)
  expect_true(all(out$tier_b$status == "gated"))
  expect_equal(unique(out$tier_b$basis), "observed_both_sides")
  expect_equal(unique(out$tier_b$n_gated), 3L)
  expect_equal(unique(out$tier_b$gate_status), "too_few_pairs")
  expect_true(all(is.na(out$tier_b$pass)))
  expect_true(is.na(out$verdict[["tier_b"]]))
})

test_that("every seam kind is gated, not just the start", {
  kinds <- c(
    "start",
    "source_switch",
    "grain_switch",
    "nuts_version_switch",
    "coverage_change",
    "indicator_switch"
  )
  years <- c(1900L, 1902L, 1904L, 1906L, 1908L, 1910L)
  seams <- purrr::map2(years, kinds, gate_seams, area_code = 700L) |>
    purrr::list_rbind()
  out <- whep::seam_gate(gate_wide_shares(), seams)

  expect_setequal(out$tier_b$seam_year, years)
  expect_setequal(unique(out$tier_b$seam_kinds), kinds)
  expect_equal(nrow(out$tier_b), 12L * length(years))

  # The start seam's 12 pairs are pooled with each other and with
  # nothing else: one gate for the vacuous basis and one for the five
  # switches, which is what keeps a vacuous rate out of a real one.
  gates <- dplyr::distinct(out$tier_b, basis, n_gated, gate_status)
  expect_equal(nrow(gates), 2L)
  expect_equal(
    gates$n_gated[gates$basis == "vacuous_by_construction"],
    12L
  )
  expect_equal(gates$n_gated[gates$basis == "observed_both_sides"], 60L)
  expect_equal(
    sort(unique(out$tier_b$seam_kinds[
      out$tier_b$basis == "vacuous_by_construction"
    ])),
    "start"
  )
})

test_that("a year that is two seams at once is gated once", {
  seams <- dplyr::bind_rows(
    gate_seams(1902L, "source_switch", area_code = 700L),
    gate_seams(1902L, "coverage_change", area_code = 700L)
  )
  out <- whep::seam_gate(gate_wide_shares(), seams)

  expect_equal(nrow(out$tier_b), 12L)
  expect_equal(
    unique(out$tier_b$seam_kinds),
    "coverage_change|source_switch"
  )
})

test_that("unjudgeable pairs are named, never counted as passes", {
  shares <- gate_wide_shares() |>
    dplyr::mutate(
      share = dplyr::if_else(
        year == 1899L & level_polity_code == "U01",
        NA_real_,
        share
      ),
      share = dplyr::if_else(
        year == 1899L & level_polity_code == "U02",
        0,
        share
      )
    ) |>
    dplyr::filter(!(year == 1899L & level_polity_code == "U03"))
  out <- whep::seam_gate(shares, gate_seams(area_code = 700L))

  status <- dplyr::select(out$tier_b, level_polity_code, status)
  expect_equal(status$status[status$level_polity_code == "U01"], "na_share")
  expect_equal(status$status[status$level_polity_code == "U02"], "zero_share")
  expect_equal(
    status$status[status$level_polity_code == "U03"],
    "no_previous_row"
  )
  expect_equal(unique(out$tier_b$n_gated), 9L)
})

test_that("a reference too small to have a Q95 is refused, not judged", {
  shares <- dplyr::filter(gate_wide_shares(), year <= 1902L)
  out <- whep::seam_gate(
    shares,
    gate_seams(1902L, "source_switch", area_code = 700L)
  )

  # Observed 1900:1902, so two observed pairs per unit, of which the
  # gated one is held out: 12 units x 1 pair = 12 reference pairs, under
  # the default minimum of 20.
  expect_equal(unique(out$tier_b$n_reference), 12L)
  expect_true(all(out$tier_b$status == "no_reference"))
  expect_equal(unique(out$tier_b$gate_status), "no_pairs")
  expect_true(is.na(out$verdict[["tier_b"]]))
})

test_that("gated pairs are held out of their own reference", {
  shares <- gate_wide_shares()
  one <- whep::seam_gate(shares, gate_seams(area_code = 700L))
  two <- whep::seam_gate(
    shares,
    dplyr::bind_rows(
      gate_seams(area_code = 700L),
      gate_seams(1905L, "source_switch", area_code = 700L)
    )
  )

  # Gating a second year removes its 12 observed pairs from the pool.
  expect_equal(
    unique(two$tier_b$n_reference),
    unique(one$tier_b$n_reference) - 12L
  )
})

# --- tier B hold-out ----------------------------------------------------------

test_that("tier B cannot tell two opposite extent proxies apart", {
  # The defect T29b exists for, as a measurement. One panel, two extent
  # proxies with opposite per-unit trends: the histories they produce
  # differ by a factor of two where it matters, and tier B scores both
  # at ZERO exceedances.
  right <- gate_trend_extent(1)
  wrong <- gate_trend_extent(-1)
  observed <- gate_noisy_observed(right)
  seams <- gate_seams(area_code = 700L)

  a <- gate_trend_backcast(right, observed)
  b <- gate_trend_backcast(wrong, observed)

  first <- min(a$year)
  ratio <- dplyr::inner_join(
    dplyr::select(
      dplyr::filter(a, year == first),
      "level_polity_code",
      share_right = "share"
    ),
    dplyr::select(
      dplyr::filter(b, year == first),
      "level_polity_code",
      share_wrong = "share"
    ),
    by = "level_polity_code"
  )
  expect_lt(min(ratio$share_wrong / ratio$share_right), 0.5)
  expect_gt(max(ratio$share_wrong / ratio$share_right), 1.6)

  ga <- whep::seam_gate(a, seams)
  gb <- whep::seam_gate(b, seams)
  expect_equal(unique(ga$tier_b$n_beyond), 0L)
  expect_equal(unique(gb$tier_b$n_beyond), 0L)
  # The seam step is a single year of smooth extent change; the
  # reference is the panel's own year-to-year noise, an order larger.
  expect_lt(max(ga$tier_b$log_ratio), 0.1)
  expect_gt(unique(ga$tier_b$q_reference), 0.25)
  # So neither is passed: both report why the number decides nothing.
  expect_equal(unique(ga$tier_b$gate_status), "vacuous_by_construction")
  expect_true(is.na(ga$verdict[["tier_b"]]))
  expect_true(is.na(gb$verdict[["tier_b"]]))
})

test_that("the hold-out separates the two histories tier B cannot", {
  right <- gate_trend_extent(1)
  wrong <- gate_trend_extent(-1)
  observed <- gate_noisy_observed(right)
  seams <- gate_seams(area_code = 700L)

  ga <- whep::seam_gate(
    gate_trend_backcast(right, observed),
    seams,
    holdout = list(extent = right)
  )
  gb <- whep::seam_gate(
    gate_trend_backcast(wrong, observed),
    seams,
    holdout = list(extent = wrong)
  )

  # Same panel, same withheld years, same reference: the extent proxy is
  # the only thing that differs between the two runs.
  expect_equal(unique(ga$tier_b_holdout$anchor_year), 1910L)
  expect_equal(unique(gb$tier_b_holdout$anchor_year), 1910L)
  expect_equal(nrow(ga$tier_b_holdout), 12L * 10L)
  expect_true(all(ga$tier_b_holdout$status == "gated"))
  expect_true(all(gb$tier_b_holdout$status == "gated"))
  expect_equal(
    unique(ga$tier_b_holdout$q_reference),
    0.290442,
    tolerance = 1e-5
  )

  fa <- unique(ga$tier_b_holdout$frac_beyond)
  fb <- unique(gb$tier_b_holdout$frac_beyond)
  band <- unique(ga$tier_b_holdout$threshold)

  # Measured at seed 1: 1 of 120 pairs beyond for the right proxy, 46 of
  # 120 for the wrong one, against a band of 0.176. The separation is
  # not a knife edge, and it holds for every seed tried (1:12).
  expect_lt(fa, band)
  expect_gt(fb, band)
  expect_gt(fb - fa, 0.2)
  expect_true(unique(ga$tier_b_holdout$pass))
  expect_false(unique(gb$tier_b_holdout$pass))
  expect_true(ga$verdict[["tier_b_holdout"]])
  expect_false(gb$verdict[["tier_b_holdout"]])
  expect_false(gb$verdict[["overall"]])

  # The row says what was tested and what is being certified by it.
  expect_equal(unique(ga$tier_b_holdout$holdout_k), 10L)
  expect_equal(unique(ga$tier_b_holdout$n_backcast_years), 10L)
  expect_setequal(unique(ga$tier_b_holdout$horizon), 1:10)
})

test_that("a hold-out shallower than the error says nothing, and says so", {
  # The leg's power comes from the horizon: a wrong per-unit trend
  # accumulates linearly while the yardstick stays one year's move. At
  # k = 3 the same two proxies are NOT separated -- both pass. That is
  # the reason `holdout_k` defaults to 10 and the reason a pass carries
  # `n_backcast_years` beside it.
  right <- gate_trend_extent(1)
  wrong <- gate_trend_extent(-1)
  observed <- gate_noisy_observed(right)
  seams <- gate_seams(area_code = 700L)
  shallow <- whep::seam_gate_tolerances(holdout_k = 3L)

  ga <- whep::seam_gate(
    gate_trend_backcast(right, observed),
    seams,
    holdout = list(extent = right),
    tolerances = shallow
  )
  gb <- whep::seam_gate(
    gate_trend_backcast(wrong, observed),
    seams,
    holdout = list(extent = wrong),
    tolerances = shallow
  )

  expect_equal(nrow(ga$tier_b_holdout), 12L * 3L)
  expect_equal(unique(ga$tier_b_holdout$anchor_year), 1903L)
  expect_true(unique(ga$tier_b_holdout$pass))
  expect_true(unique(gb$tier_b_holdout$pass))
})

test_that("the hold-out band counts units, not pairs", {
  # A unit's ten errors all carry its anchor year's own noise, so they
  # are one cluster and not ten independent draws. Dividing by pairs
  # instead of units narrows the band by sqrt(10) and flags proxies that
  # are right.
  right <- gate_trend_extent(1)
  observed <- gate_noisy_observed(right)
  out <- whep::seam_gate(
    gate_trend_backcast(right, observed),
    gate_seams(area_code = 700L),
    holdout = list(extent = right)
  )
  tol <- whep::seam_gate_tolerances()

  expect_equal(unique(out$tier_b_holdout$n_gated), 120L)
  expect_equal(unique(out$tier_b_holdout$n_units_gated), 12L)
  expect_equal(
    unique(out$tier_b_holdout$threshold),
    tol$null_rate +
      tol$binomial_sigma * sqrt(tol$null_rate * (1 - tol$null_rate) / 12)
  )
})

test_that("the hold-out holds its own window out of the reference", {
  right <- gate_trend_extent(1)
  observed <- gate_noisy_observed(right)
  shares <- gate_trend_backcast(right, observed)
  seams <- gate_seams(area_code = 700L)

  ten <- whep::seam_gate(shares, seams, holdout = list(extent = right))
  twelve <- whep::seam_gate(
    shares,
    seams,
    holdout = list(extent = right),
    tolerances = whep::seam_gate_tolerances(holdout_k = 12L)
  )

  # Observed 1900:1930. With the anchor at 1910 the reference is the 20
  # pairs above it, per unit; two more withheld years take two more.
  expect_equal(unique(ten$tier_b_holdout$n_reference), 12L * 20L)
  expect_equal(unique(twelve$tier_b_holdout$n_reference), 12L * 18L)
})

test_that("a series too short to withhold is not applicable, not a pass", {
  right <- gate_trend_extent(1)
  observed <- gate_noisy_observed(right, t0 = 1925L)
  shares <- gate_trend_backcast(right, observed)
  out <- whep::seam_gate(
    shares,
    gate_seams(1925L, area_code = 700L),
    holdout = list(extent = right)
  )

  # Six observed years, ten asked for: the leg refuses rather than
  # quietly running at a shorter horizon.
  expect_equal(nrow(out$tier_b_holdout), 1L)
  expect_equal(out$tier_b_holdout$status, "not_applicable_short_series")
  expect_equal(out$tier_b_holdout$gate_status, "not_applicable")
  expect_equal(out$tier_b_holdout$n_observed_years, 6L)
  expect_true(is.na(out$tier_b_holdout$anchor_year))
  expect_true(is.na(out$tier_b_holdout$pass))
  expect_true(is.na(out$verdict[["tier_b_holdout"]]))
})

test_that("without an extent the start seam is left with no evidence", {
  right <- gate_trend_extent(1)
  observed <- gate_noisy_observed(right)
  out <- whep::seam_gate(
    gate_trend_backcast(right, observed),
    gate_seams(area_code = 700L)
  )

  expect_equal(nrow(out$tier_b_holdout), 1L)
  expect_equal(out$tier_b_holdout$status, "not_applicable_no_extent")
  expect_equal(out$tier_b_holdout$gate_status, "not_applicable")
  expect_true(is.na(out$tier_b_holdout$pass))
  expect_true(is.na(out$verdict[["tier_b_holdout"]]))
  # Neither tier B nor its hold-out has anything to say about this seam,
  # and the verdict says NA twice rather than TRUE once.
  expect_true(is.na(out$verdict[["tier_b"]]))
})

test_that("a series with no start seam is not the hold-out's business", {
  right <- gate_trend_extent(1)
  observed <- gate_noisy_observed(right)
  out <- whep::seam_gate(
    gate_trend_backcast(right, observed),
    gate_seams(1905L, "source_switch", area_code = 700L),
    holdout = list(extent = right)
  )

  expect_equal(nrow(out$tier_b_holdout), 0L)
  expect_true(is.na(out$verdict[["tier_b_holdout"]]))
  expect_equal(unique(out$tier_b$basis), "observed_both_sides")
})

test_that("the hold-out refuses to be handed its own anchor", {
  right <- gate_trend_extent(1)
  observed <- gate_noisy_observed(right)
  shares <- gate_trend_backcast(right, observed)
  seams <- gate_seams(area_code = 700L)

  expect_error(
    whep::seam_gate(shares, seams, holdout = list(args = list())),
    "must be a list with an"
  )
  expect_error(
    whep::seam_gate(shares, seams, holdout = list(extent = right, k = 3)),
    "unknown element"
  )
  expect_error(
    whep::seam_gate(
      shares,
      seams,
      holdout = list(extent = dplyr::select(right, -"extent_ha"))
    ),
    "missing column"
  )
  expect_error(
    whep::seam_gate(
      shares,
      seams,
      holdout = list(extent = right, args = list(seam = "mine"))
    ),
    "which the leg sets"
  )
  # The back-cast reads two provenance columns the gate's own contract
  # does not ask for; without them the leg cannot run at all.
  expect_error(
    whep::seam_gate(
      dplyr::select(shares, -"indicator_used"),
      seams,
      holdout = list(extent = right)
    ),
    "missing column"
  )
})

test_that("an override that does not take is unscored, not a pass", {
  # The trap the leg has to avoid: when the re-run anchors on nothing --
  # here because no observed row carries the binding indicator asked for
  # -- `backcast_admin_shares()` hands the observations straight back. A
  # leg that scored those would report a perfect reconstruction of the
  # very years it was supposed to withhold.
  right <- gate_trend_extent(1)
  observed <- gate_noisy_observed(right)
  out <- whep::seam_gate(
    gate_trend_backcast(right, observed),
    gate_seams(area_code = 700L),
    holdout = list(
      extent = right,
      args = list(binding_indicator = "production")
    )
  )

  expect_true(all(out$tier_b_holdout$status == "not_reconstructed"))
  expect_true(all(is.na(out$tier_b_holdout$log_ratio)))
  expect_equal(unique(out$tier_b_holdout$n_gated), 0L)
  expect_true(is.na(out$verdict[["tier_b_holdout"]]))
})

test_that("the hold-out passes its settings to the back-cast", {
  # `args` is how a run's own settings reach the re-run. A `max_gap` of
  # zero leaves every withheld year unfilled, which the leg reports as
  # unscored rather than as a pass.
  right <- gate_trend_extent(1)
  observed <- gate_noisy_observed(right)
  out <- whep::seam_gate(
    gate_trend_backcast(right, observed),
    gate_seams(area_code = 700L),
    holdout = list(
      extent = right,
      args = list(settings = list(max_gap = 0))
    )
  )

  expect_true(all(out$tier_b_holdout$status == "na_share"))
  expect_equal(unique(out$tier_b_holdout$n_gated), 0L)
  expect_equal(unique(out$tier_b_holdout$gate_status), "no_pairs")
  expect_true(is.na(out$verdict[["tier_b_holdout"]]))
})

# --- seam agnosticism and the empty back-cast ---------------------------------

test_that("moving t0 moves treatment, and the gate says which", {
  early <- gate_backcast_1890()
  late <- gate_backcast_1890(
    seam = tibble::tibble(area_code = 910L, item_prod_code = 15L, t0 = 1905L)
  )

  key <- c("level_polity_code", "year")
  joined <- dplyr::inner_join(
    dplyr::select(early, dplyr::all_of(key), share, treatment),
    dplyr::select(late, dplyr::all_of(key), share, treatment),
    by = key,
    suffix = c("_early", "_late")
  )
  # Only `treatment` moves: the shares are seam-agnostic because the
  # helper's observed vector is the extent vector at every year.
  expect_equal(joined$share_early, joined$share_late, tolerance = 1e-8)
  moved <- dplyr::filter(joined, treatment_early != treatment_late)
  expect_equal(sort(unique(moved$year)), 1900:1904)

  # The gate reads t0 off the table, so it sees the move against a seam
  # list that still says 1900.
  gated <- whep::seam_gate(late, gate_seams())
  expect_equal(gated$tier_a$t0, 1905L)
  expect_equal(gated$tier_a$seam_start_year, 1900L)
  expect_equal(gated$tier_a$reason, "anchor_not_seam_start")
})

test_that("a t0 at the first fixture year is a no-op the gate reads", {
  # The helper's shares start at 1900; observed rows for every extent
  # year instead put t0 at the first year there is, so the back-cast
  # window is empty.
  first <- min(.seam1890_years())
  every_year <- .seam1890_extent() |>
    dplyr::mutate(share = extent_ha / sum(extent_ha), .by = year) |>
    dplyr::mutate(
      item_prod_code = 15L,
      indicator_used = "area_harvested",
      treatment_year = "observed"
    ) |>
    dplyr::select(
      "area_code",
      "level",
      "item_prod_code",
      "indicator_used",
      "level_polity_code",
      "year",
      "share",
      "treatment_year"
    )
  full <- whep::backcast_admin_shares(every_year, .seam1890_extent())$shares

  expect_equal(nrow(full), nrow(every_year))
  expect_true(all(full$treatment == "observed"))

  out <- whep::seam_gate(full, gate_seams(seam_year = first))
  expect_equal(out$tier_a$t0, first)
  expect_true(out$tier_a$pass)
  # The seam is the first year there is, so it has no pair to score:
  # vacuous by construction in the other way a start seam can be, with
  # nothing before it rather than a back-cast row before it.
  expect_equal(nrow(out$tier_b), 3L)
  expect_true(all(out$tier_b$status == "no_previous_row"))
  expect_equal(unique(out$tier_b$basis), "vacuous_by_construction")
  expect_equal(unique(out$tier_b$gate_status), "vacuous_by_construction")
  expect_true(is.na(out$verdict[["tier_b"]]))
})

# --- tier C -------------------------------------------------------------------

test_that("tier C is unevaluated without cells", {
  out <- whep::seam_gate(gate_backcast_1890(), gate_seams())

  expect_equal(nrow(out$tier_c), 0L)
  expect_true(is.na(out$verdict[["tier_c"]]))
})

test_that("tier C passes a smooth cell table", {
  out <- whep::seam_gate(
    gate_backcast_1890(),
    gate_seams(),
    cells = gate_cells()
  )

  expect_equal(nrow(out$tier_c), 1L)
  expect_equal(out$tier_c$seam_year, 1900L)
  expect_equal(out$tier_c$n_series_seam, 6L)
  expect_equal(out$tier_c$n_flag_seam, 0L)
  expect_equal(out$tier_c$flag_rate_seam, 0)
  expect_equal(out$tier_c$excess, 0)
  expect_equal(out$tier_c$reason, "")
  expect_true(out$tier_c$pass)
  expect_false(out$tier_c$regime_checked)
})

test_that("tier C fails a seam pair that flags where its neighbours do not", {
  cells <- gate_cells() |>
    dplyr::mutate(
      rainfed_ha = dplyr::if_else(
        year >= 1900L & lon %in% c(10.25, 10.75, 11.25),
        rainfed_ha * 4,
        rainfed_ha
      )
    )
  out <- whep::seam_gate(gate_backcast_1890(), gate_seams(), cells = cells)

  expect_equal(out$tier_c$n_flag_prev, 0L)
  expect_equal(out$tier_c$n_flag_next, 0L)
  expect_gt(out$tier_c$n_flag_seam, 0L)
  expect_gt(out$tier_c$excess, 0.01)
  expect_equal(out$tier_c$reason, "seam_flag_rate_excess")
  expect_false(out$tier_c$pass)
  expect_false(out$verdict[["overall"]])
})

test_that("tier C says when it had no regime column to check", {
  # Nothing in the package writes a `regime` column today, so on the
  # shipped crop-level output this axis is never evaluated. A gate that
  # passed while saying nothing about it would read as evidence that no
  # regime flipped: the report says how many gates are in that state.
  expect_message(
    out <- whep::seam_gate(
      gate_backcast_1890(),
      gate_seams(),
      cells = gate_cells()
    ),
    "1 with the regime axis unchecked"
  )
  expect_false(out$tier_c$regime_checked)
  # `NA`, not `0`: an axis that was not evaluated has no count of
  # mismatches, and a zero there reads as a measurement.
  expect_true(is.na(out$tier_c$n_regime_mismatch))
  expect_true(out$tier_c$pass)

  expect_message(
    whep::seam_gate(
      gate_backcast_1890(),
      gate_seams(),
      cells = gate_cells(regime = function(cell, year) "type_aware")
    ),
    "0 with the regime axis unchecked"
  )
})

test_that("tier C fails a regime flip on its own", {
  steady <- gate_cells(regime = function(cell, year) "type_aware")
  flipped <- gate_cells(
    regime = function(cell, year) {
      dplyr::if_else(cell == 1L & year >= 1900L, "uniform", "type_aware")
    }
  )

  ok <- whep::seam_gate(gate_backcast_1890(), gate_seams(), cells = steady)
  bad <- whep::seam_gate(gate_backcast_1890(), gate_seams(), cells = flipped)

  expect_true(ok$tier_c$regime_checked)
  expect_equal(ok$tier_c$n_regime_mismatch, 0L)
  expect_true(ok$tier_c$pass)

  expect_equal(bad$tier_c$n_regime_mismatch, 1L)
  expect_equal(bad$tier_c$reason, "regime_flip")
  expect_false(bad$tier_c$pass)
  # The flip alone decides: the flag rates are the steady table's.
  expect_equal(bad$tier_c$flag_rate_seam, ok$tier_c$flag_rate_seam)
})

test_that("tier C drops cells under the hectare floor before scanning", {
  # A cell of 10 ha that triples at the seam: a wild ratio on a
  # quantity too small to mean anything.
  tiny <- tibble::tibble(
    lon = 20.25,
    lat = 40.25,
    year = 1898:1901,
    area_code = 910L,
    crop_name = "wheat",
    rainfed_ha = c(10, 10, 30, 30),
    irrigated_ha = 0
  )
  cells <- dplyr::bind_rows(gate_cells(), tiny)

  floored <- whep::seam_gate(
    gate_backcast_1890(),
    gate_seams(),
    cells = cells
  )
  raised <- whep::seam_gate(
    gate_backcast_1890(),
    gate_seams(),
    cells = cells,
    tolerances = whep::seam_gate_tolerances(cell_min_ha = 1)
  )

  expect_equal(floored$tier_c$n_series_seam, 6L)
  expect_equal(floored$tier_c$n_flag_seam, 0L)
  expect_equal(raised$tier_c$n_series_seam, 7L)
  expect_equal(raised$tier_c$n_flag_seam, 1L)
})

test_that("tier C scans exactly the three pairs of each seam", {
  # Cells reach 1901, so (t0, t0+1) is scannable; drop 1897 and the
  # (t0-2, t0-1) pair still is, because it needs 1898 and 1899 only.
  out <- whep::seam_gate(
    gate_backcast_1890(),
    gate_seams(),
    cells = gate_cells(years = 1898:1901)
  )
  expect_equal(
    c(out$tier_c$n_series_prev, out$tier_c$n_series_seam),
    c(6L, 6L)
  )
  expect_equal(out$tier_c$n_series_next, 6L)

  # With no year after t0 the next pair cannot be scanned and the
  # neighbour mean falls back to the one pair that could be.
  short <- whep::seam_gate(
    gate_backcast_1890(),
    gate_seams(),
    cells = gate_cells(years = 1898:1900)
  )
  expect_equal(short$tier_c$n_series_next, 0L)
  expect_true(is.na(short$tier_c$flag_rate_next))
  expect_equal(short$tier_c$neighbour_rate, short$tier_c$flag_rate_prev)

  # With no neighbour at all the gate reports itself unevaluable.
  none <- whep::seam_gate(
    gate_backcast_1890(),
    gate_seams(),
    cells = gate_cells(years = 1899:1900)
  )
  expect_true(is.na(none$tier_c$neighbour_rate))
  expect_equal(none$tier_c$reason, "no_neighbour_pair")
  expect_true(is.na(none$tier_c$pass))
})

test_that("tier C says so when it drops a cell row it cannot use", {
  holed <- gate_cells() |>
    dplyr::mutate(
      rainfed_ha = dplyr::if_else(
        year == 1900L & lon == 10.25,
        NA_real_,
        rainfed_ha
      )
    )
  expect_warning(
    out <- whep::seam_gate(gate_backcast_1890(), gate_seams(), cells = holed),
    "harvested area is missing"
  )
  # The dropped row leaves its series with only one of the seam pair's
  # two years, so the series is not scanned rather than scanned wrong.
  expect_equal(out$tier_c$n_series_seam, 5L)
  expect_equal(out$tier_c$n_series_prev, 6L)
})

test_that("tier C keys on the compartment, so one cell's units differ", {
  base <- gate_cells(n_cells = 2L)
  split <- dplyr::bind_rows(
    dplyr::mutate(base, level_polity_code = "A1"),
    dplyr::mutate(base, level_polity_code = "A2")
  )
  out <- whep::seam_gate(gate_backcast_1890(), gate_seams(), cells = split)

  # Four compartment series, not two: the same (lon, lat) held by two
  # units is two series.
  expect_equal(out$tier_c$n_series_seam, 4L)
})

# --- contracts and invariants -------------------------------------------------

test_that("seam_gate refuses malformed input but never a failed gate", {
  shares <- gate_backcast_1890()

  expect_error(
    whep::seam_gate(dplyr::select(shares, -"share"), gate_seams()),
    "missing column"
  )
  expect_error(
    whep::seam_gate(shares, dplyr::select(gate_seams(), -"seam_kind")),
    "missing column"
  )
  expect_error(
    whep::seam_gate(dplyr::bind_rows(shares, shares), gate_seams()),
    "repeats"
  )
  expect_error(
    whep::seam_gate(
      shares,
      gate_seams(),
      cells = dplyr::select(gate_cells(), -"rainfed_ha")
    ),
    "no harvested area"
  )

  # A failing gate is a return value, not a condition.
  failing <- expect_no_error(
    whep::seam_gate(
      gate_inject_step(gate_wide_shares(t0 = 1890L), t0 = 1902L),
      gate_seams(1902L, "source_switch", area_code = 700L)
    )
  )
  expect_false(failing$verdict[["overall"]])
})

test_that("a seam naming a series the shares do not carry is refused", {
  shares <- gate_backcast_1890()

  # The whole seam list from another run: every tier evaluates nothing
  # and the gate used to pronounce the run passed.
  expect_error(
    whep::seam_gate(shares, gate_seams(area_code = 901L)),
    class = "whep_seam_gate_seams_unmatched"
  )
  # The realistic shape is partial: most seams match, one names a series
  # the table does not carry and so is gated by nothing (area_code 902L
  # resolves at Boundary 1 to RASI-1850-2025).
  expect_error(
    whep::seam_gate(
      shares,
      dplyr::bind_rows(gate_seams(), gate_seams(area_code = 902L))
    ),
    "RASI-1850-2025",
    class = "whep_seam_gate_seams_unmatched"
  )
  # A seam for an item the share table does not carry is the same
  # mismatch, on a key the container code cannot show.
  expect_error(
    whep::seam_gate(shares, gate_seams(item_prod_code = 44L)),
    class = "whep_seam_gate_seams_unmatched"
  )

  # A matched pair is untouched, and so is the documented tier-C-only
  # call, which passes a zero-row share table on purpose.
  expect_no_error(whep::seam_gate(shares, gate_seams()))
  expect_no_error(
    whep::seam_gate(shares[0, ], gate_seams(), cells = gate_cells())
  )
})

test_that("the gate reports a summary and returns five elements", {
  expect_message(
    out <- whep::seam_gate(gate_wide_shares(), gate_seams(area_code = 700L)),
    "seam_gate"
  )
  expect_setequal(
    names(out),
    c("tier_a", "tier_b", "tier_b_holdout", "tier_c", "verdict")
  )
  expect_s3_class(out$tier_a, "tbl_df")
  expect_s3_class(out$tier_b, "tbl_df")
  expect_s3_class(out$tier_b_holdout, "tbl_df")
  expect_s3_class(out$tier_c, "tbl_df")
  expect_type(out$verdict, "logical")
})

test_that("an empty seam list leaves every tier's shape intact", {
  empty <- gate_seams()[0, ]
  out <- whep::seam_gate(gate_backcast_1890(), empty)

  expect_equal(nrow(out$tier_b), 0L)
  expect_equal(nrow(out$tier_b_holdout), 0L)
  expect_equal(nrow(out$tier_c), 0L)
  expect_true(is.na(out$verdict[["tier_b"]]))
  expect_true(is.na(out$verdict[["tier_b_holdout"]]))
  expect_setequal(names(out$tier_b), whep:::.sg_tier_b_cols())
  expect_setequal(names(out$tier_b_holdout), whep:::.sg_holdout_cols())
})

test_that("no seam year is hardcoded anywhere in the gate", {
  # Deparsing the function bodies is the check that survives the built
  # tarball, where `R/` is absent -- and it drops comments for free, so
  # a year named in prose is not a false positive.
  objects <- c(
    "seam_gate",
    "seam_gate_tolerances",
    grep("^\\.sg_", ls(asNamespace("whep"), all.names = TRUE), value = TRUE)
  )
  # This check reads SOURCE, so it cannot run on an instrumented build.
  #
  # It failed on `test-coverage` while passing everywhere else. Under covr each
  # expression is wrapped in a `covr:::count()` call whose trace key embeds the
  # source line number, and in a 1,757-line file those keys read 1636, 1689,
  # 1715 -- which the year pattern matches exactly. The check failed on its own
  # line numbers while reporting years that appear nowhere in the gate, so it
  # looked like the defect it exists to catch.
  #
  # Two defences, because a filter alone depends on covr's internal shape:
  # skip where the package is instrumented, and drop trace lines anywhere else.
  # The invariant is still enforced on every other surface -- R CMD check on
  # four platforms, the offline job, and a local run.
  testthat::skip_if(
    nzchar(Sys.getenv("R_COVR")),
    "covr instruments the body; its trace keys carry source line numbers"
  )

  code <- unlist(lapply(objects, function(nm) {
    fn <- get(nm, envir = asNamespace("whep"))
    c(deparse(body(fn)), deparse(formals(fn)))
  }))
  code <- code[!grepl("covr|:::count\\(|\\.R:[0-9]+:[0-9]+", code)]

  # `L?` is load-bearing: an R year literal is written `1961L`, and
  # `\\b` finds no boundary between the digit and the suffix, so a
  # pattern without it is blind to exactly the form being hunted.
  any_year <- "\\b(1[6-9][0-9]{2}|20[0-9]{2})L?\\b"
  named_year <- "\\b(1961|1850|1962)L?\\b"

  # Positive control first: both patterns fire on lines that do hold a
  # year, so the assertions below are evidence rather than a regex that
  # silently matches nothing.
  planted <- c("  t0 <- 1961L", "  years <- 1850:1962", "  x <- seam_year")
  expect_equal(grepl(named_year, planted), c(TRUE, TRUE, FALSE))
  expect_equal(
    unlist(regmatches(planted, gregexpr(any_year, planted))),
    c("1961L", "1850", "1962")
  )

  expect_gt(length(objects), 20L)
  expect_false(any(grepl(named_year, code)))
  # Nothing that could be a year at all: the gate's only literals are
  # tolerances, quantiles and small counts.
  expect_equal(unlist(regmatches(code, gregexpr(any_year, code))), character(0))
})

test_that("the shared 1890 back-cast is the one a fresh build gives", {
  # Guard for the once-per-file fixture at the top: every test that read the
  # shared copy has run by now, so a test that mutated it in place, or a
  # cache that went stale, fails here rather than passing silently.
  shared <- gate_backcast_1890()
  expect_false(is.null(gate_cache$backcast_1890))
  expect_identical(shared, gate_backcast_1890_build())
  expect_s3_class(shared, "tbl_df")
  expect_false(data.table::is.data.table(shared))

  # The same for the two-history back-casts the hold-out tests share.
  right <- gate_trend_extent(1)
  wrong <- gate_trend_extent(-1)
  observed <- gate_noisy_observed(right)
  expect_identical(
    gate_trend_backcast(right, observed),
    whep::backcast_admin_shares(observed, right)$shares
  )
  expect_identical(
    gate_trend_backcast(wrong, observed),
    whep::backcast_admin_shares(observed, wrong)$shares
  )
  expect_gte(length(gate_cache$trend), 2L)
})

# --- Native polity_code execution and parity (Policy 11, #1674) ---------------

test_that("seam_gate runs natively on polity_code across all tiers with parity", {
  extent_legacy <- gate_trend_extent(1, area_code = 203L)
  observed_legacy <- gate_noisy_observed(extent_legacy)
  shares_legacy <- gate_trend_backcast(extent_legacy, observed_legacy)
  seams_legacy <- dplyr::bind_rows(
    gate_seams(1900L, "start", area_code = 203L),
    gate_seams(1915L, "source_switch", area_code = 203L)
  )
  cells_legacy <- gate_cells(years = 1898:1917, area_code = 203L)

  to_polity <- function(tbl) {
    tbl |>
      dplyr::mutate(polity_code = "ESP-1800-2025") |>
      dplyr::select(-"area_code")
  }
  shares_polity <- to_polity(shares_legacy)
  seams_polity <- to_polity(seams_legacy)
  cells_polity <- to_polity(cells_legacy)
  extent_polity <- to_polity(extent_legacy)

  out_polity <- suppressMessages(whep::seam_gate(
    shares_polity,
    seams_polity,
    cells = cells_polity,
    holdout = list(extent = extent_polity)
  ))
  out_legacy <- suppressMessages(whep::seam_gate(
    shares_legacy,
    seams_legacy,
    cells = cells_legacy,
    holdout = list(extent = extent_legacy)
  ))

  for (tier_nm in c("tier_a", "tier_b", "tier_b_holdout", "tier_c")) {
    expect_false("area_code" %in% names(out_polity[[tier_nm]]))
    expect_true("polity_code" %in% names(out_polity[[tier_nm]]))
    expect_identical(
      unique(out_polity[[tier_nm]]$polity_code),
      "ESP-1800-2025"
    )
  }
  expect_identical(out_polity$verdict, out_legacy$verdict)
  expect_equal(out_polity$tier_a, out_legacy$tier_a, tolerance = 1e-12)
  expect_equal(out_polity$tier_b, out_legacy$tier_b, tolerance = 1e-12)
  expect_equal(
    out_polity$tier_b_holdout,
    out_legacy$tier_b_holdout,
    tolerance = 1e-12
  )
  expect_equal(out_polity$tier_c, out_legacy$tier_c, tolerance = 1e-12)
  expect_equal(out_polity$tier_a$share_sum, 1, tolerance = 1e-12)
  expect_true(out_polity$verdict[["overall"]])
})

test_that("seam_gate aborts on unmatched polity_code seams or missing key", {
  shares_polity <- gate_backcast_1890() |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  seams_bad <- gate_seams() |>
    dplyr::mutate(polity_code = "FRA-1945-2025") |>
    dplyr::select(-"area_code")

  expect_error(
    whep::seam_gate(shares_polity, seams_bad),
    "FRA-1945-2025",
    class = "whep_seam_gate_seams_unmatched"
  )
  expect_error(
    whep::seam_gate(
      dplyr::select(shares_polity, -"polity_code"),
      seams_bad
    ),
    class = "whep_missing_polity_key"
  )
})

test_that("seam_gate Tier C handles NA regime flips, duplicate cell keys, and restricted provenance", {
  shares_polity <- gate_backcast_1890() |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  seams_polity <- gate_seams() |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  cells <- tibble::tribble(
    ~lon, ~lat, ~year, ~polity_code, ~crop_name, ~harvested_ha, ~regime,
    -3.75, 40.25, 1898L, "ESP-1800-2025", "Wheat", 500, "r1",
    -3.75, 40.25, 1899L, "ESP-1800-2025", "Wheat", 500, NA_character_,
    -3.75, 40.25, 1900L, "ESP-1800-2025", "Wheat", 500, "r1",
    -3.75, 40.25, 1901L, "ESP-1800-2025", "Wheat", 500, "r1",
    -3.25, 40.25, 1898L, "ESP-1800-2025", "Wheat", 500, "r1",
    -3.25, 40.25, 1899L, "ESP-1800-2025", "Wheat", 500, "r1",
    -3.25, 40.25, 1900L, "ESP-1800-2025", "Wheat", 500, "r1",
    -3.25, 40.25, 1901L, "ESP-1800-2025", "Wheat", 500, "r1"
  )
  # NA -> "r1" across seam (1899 -> 1900) counts as a regime mismatch
  cells_restr <- whep:::.mark_restricted_derived(cells)
  out <- suppressMessages(whep::seam_gate(
    shares_polity,
    seams_polity,
    cells = cells_restr
  ))
  expect_identical(out$tier_c$n_regime_mismatch, 1L)
  expect_identical(out$tier_c$reason, "regime_flip")
  expect_false(out$tier_c$pass)
  for (nm in c("tier_a", "tier_b", "tier_b_holdout", "tier_c")) {
    expect_identical(whep::whep_data_access(out[[nm]]), "restricted")
  }

  # Duplicate key within a year exercises the fallback scan and mismatch paths
  cells_dup <- dplyr::bind_rows(cells, cells[cells$year == 1900L, ][1L, ])
  out_dup <- suppressMessages(whep::seam_gate(
    shares_polity,
    seams_polity,
    cells = cells_dup
  ))
  expect_identical(out_dup$tier_c$n_regime_mismatch, 1L)
  expect_identical(out_dup$tier_c$n_series_seam, 2L)

  # Duplicate shares_backcast counts distinct duplicated unit-year keys
  dup_shares <- dplyr::bind_rows(
    shares_polity,
    shares_polity[1L, ],
    shares_polity[1L, ]
  )
  expect_error(
    whep::seam_gate(dup_shares, seams_polity),
    "repeats 1 unit-year row"
  )
})

# --- Hardened offline invariants and edge cases -------------------------------

test_that("seam_gate is deterministic and invariant to input row order", {
  ext <- gate_trend_extent(1, area_code = 203L) |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  obs <- gate_noisy_observed(gate_trend_extent(1, area_code = 203L))
  sh <- gate_trend_backcast(gate_trend_extent(1, area_code = 203L), obs) |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  sm <- dplyr::bind_rows(
    gate_seams(1900L, "start", area_code = 203L),
    gate_seams(1915L, "source_switch", area_code = 203L)
  ) |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  cel <- gate_cells(years = 1898:1917, area_code = 203L) |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")

  ref1 <- suppressMessages(whep::seam_gate(
    sh,
    sm,
    cells = cel,
    holdout = list(extent = ext)
  ))
  ref2 <- suppressMessages(whep::seam_gate(
    sh,
    sm,
    cells = cel,
    holdout = list(extent = ext)
  ))
  expect_identical(ref1, ref2)

  rev_rows <- function(df) df[rev(seq_len(nrow(df))), , drop = FALSE]
  rev_out <- suppressMessages(whep::seam_gate(
    rev_rows(sh),
    rev_rows(sm),
    cells = rev_rows(cel),
    holdout = list(extent = rev_rows(ext))
  ))

  expect_identical(rev_out$verdict, ref1$verdict)
  expect_equal(
    dplyr::arrange(
      rev_out$tier_a,
      .data$polity_code,
      .data$level,
      .data$item_prod_code
    ),
    dplyr::arrange(
      ref1$tier_a,
      .data$polity_code,
      .data$level,
      .data$item_prod_code
    ),
    tolerance = 1e-12
  )
  expect_equal(
    dplyr::arrange(
      rev_out$tier_b,
      .data$polity_code,
      .data$level,
      .data$item_prod_code,
      .data$level_polity_code,
      .data$seam_year
    ),
    dplyr::arrange(
      ref1$tier_b,
      .data$polity_code,
      .data$level,
      .data$item_prod_code,
      .data$level_polity_code,
      .data$seam_year
    ),
    tolerance = 1e-12
  )
  expect_equal(
    dplyr::arrange(
      rev_out$tier_b_holdout,
      .data$polity_code,
      .data$level,
      .data$item_prod_code,
      .data$level_polity_code,
      .data$year
    ),
    dplyr::arrange(
      ref1$tier_b_holdout,
      .data$polity_code,
      .data$level,
      .data$item_prod_code,
      .data$level_polity_code,
      .data$year
    ),
    tolerance = 1e-12
  )
  expect_equal(
    dplyr::arrange(rev_out$tier_c, .data$polity_code, .data$seam_year),
    dplyr::arrange(ref1$tier_c, .data$polity_code, .data$seam_year),
    tolerance = 1e-12
  )
})

test_that("tier A handles scaling invariance, identity_floor, missing/Inf shares, and multi-start seams", {
  base_sh <- gate_backcast_1890() |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  base_sm <- gate_seams() |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")

  # Uniform positive scaling of `value` leaves Tier A invariant.
  ref_a <- suppressMessages(whep::seam_gate(base_sh, base_sm))$tier_a
  scaled_a <- suppressMessages(whep::seam_gate(
    dplyr::mutate(base_sh, value = .data$value * 1e6),
    base_sm
  ))$tier_a
  expect_equal(scaled_a$max_rel_diff, ref_a$max_rel_diff, tolerance = 1e-12)
  expect_identical(scaled_a$basis, "value")
  expect_true(scaled_a$pass)

  # `identity_floor` guards a zero-value unit from division by zero.
  zero_u <- base_sh |>
    dplyr::mutate(
      value = dplyr::if_else(
        .data$year == 1900L & .data$level_polity_code == "S1",
        0,
        .data$value
      )
    ) |>
    dplyr::mutate(
      share = dplyr::if_else(
        .data$year == 1900L,
        .data$value / sum(.data$value),
        .data$share
      ),
      .by = "year"
    )
  out_z <- suppressMessages(whep::seam_gate(zero_u, base_sm))
  expect_identical(out_z$tier_a$basis, "value")
  expect_true(is.finite(out_z$tier_a$max_rel_diff))
  expect_true(out_z$tier_a$pass)

  # All-zero or partial-NA `value` at anchor falls back cleanly to share_only.
  all_zero_v <- suppressMessages(whep::seam_gate(
    dplyr::mutate(base_sh, value = 0),
    base_sm
  ))
  expect_identical(all_zero_v$tier_a$basis, "share_only")
  expect_true(is.na(all_zero_v$tier_a$max_rel_diff))
  expect_true(all_zero_v$tier_a$pass)

  part_na_v <- base_sh |>
    dplyr::mutate(
      value = dplyr::if_else(
        .data$year == 1900L & .data$level_polity_code == "S1",
        NA_real_,
        .data$value
      )
    )
  out_pna <- suppressMessages(whep::seam_gate(part_na_v, base_sm))
  expect_identical(out_pna$tier_a$basis, "share_only")
  expect_true(is.na(out_pna$tier_a$max_rel_diff))
  expect_true(out_pna$tier_a$pass)

  # Missing share at t0 fails with anchor_share_missing; Inf fails unit sum.
  na_sh <- base_sh |>
    dplyr::mutate(
      share = dplyr::if_else(
        .data$year == 1900L & .data$level_polity_code == "S1",
        NA_real_,
        .data$share
      )
    )
  out_nash <- suppressMessages(whep::seam_gate(na_sh, base_sm))
  expect_false(out_nash$tier_a$pass)
  expect_identical(out_nash$tier_a$reason, "anchor_share_missing")

  inf_sh <- base_sh |>
    dplyr::mutate(
      share = dplyr::if_else(
        .data$year == 1900L & .data$level_polity_code == "S1",
        Inf,
        .data$share
      )
    )
  out_infsh <- suppressMessages(whep::seam_gate(inf_sh, base_sm))
  expect_false(out_infsh$tier_a$pass)
  expect_identical(out_infsh$tier_a$reason, "anchor_shares_not_unit_sum")

  # Multiple start seams for one series resolve to min(seam_year).
  two_starts <- dplyr::bind_rows(
    base_sm,
    dplyr::mutate(base_sm, seam_year = 1905L)
  )
  out_2s <- suppressMessages(whep::seam_gate(base_sh, two_starts))
  expect_identical(out_2s$tier_a$seam_start_year, 1900L)
  expect_true(out_2s$tier_a$pass)
})

test_that("tier B math invariants, container isolation, gaps, negative shares, and 1-row inputs hold", {
  # Exact log-ratio identity and symmetry.
  lr <- whep:::.sg_log_ratio(
    c(0.2, 0.8, 0, -0.1, NA),
    c(0.8, 0.2, 0.5, 0.5, 0.5)
  )
  expect_equal(lr[1L], abs(log(0.2 / 0.8)), tolerance = 1e-12)
  expect_equal(lr[1L], lr[2L], tolerance = 1e-12)
  expect_true(all(is.na(lr[3L:5L])))

  # Binomial band monotonicity with n and sigma.
  tol <- whep::seam_gate_tolerances()
  b_vals <- whep:::.sg_binomial_band(c(0L, 4L, 12L, 40L), tol)
  expect_true(is.na(b_vals[1L]))
  expect_gt(b_vals[2L], b_vals[3L])
  expect_gt(b_vals[3L], b_vals[4L])
  tol_wide <- whep::seam_gate_tolerances(binomial_sigma = 3)
  expect_gt(
    whep:::.sg_binomial_band(12L, tol_wide),
    whep:::.sg_binomial_band(12L, tol)
  )

  # Two containers: injecting a seam step in container 2 leaves container 1 unchanged.
  c1 <- gate_wide_shares(t0 = 1890L, area_code = 700L) |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  c2_clean <- gate_wide_shares(t0 = 1890L, area_code = 700L) |>
    dplyr::mutate(polity_code = "FRA-1945-2025") |>
    dplyr::select(-"area_code")
  c2_bad <- gate_inject_step(
    gate_wide_shares(t0 = 1890L, area_code = 700L),
    t0 = 1902L
  ) |>
    dplyr::mutate(polity_code = "FRA-1945-2025") |>
    dplyr::select(-"area_code")
  sm_two <- tibble::tribble(
    ~polity_code,    ~level, ~item_prod_code, ~seam_year, ~seam_kind,
    "ESP-1800-2025", 1L,     15L,             1902L,      "source_switch",
    "FRA-1945-2025", 1L,     15L,             1902L,      "source_switch"
  )
  out_clean <- suppressMessages(whep::seam_gate(
    dplyr::bind_rows(c1, c2_clean),
    sm_two
  ))
  out_mixed <- suppressMessages(whep::seam_gate(
    dplyr::bind_rows(c1, c2_bad),
    sm_two
  ))
  expect_identical(
    dplyr::filter(out_mixed$tier_b, .data$polity_code == "ESP-1800-2025"),
    dplyr::filter(out_clean$tier_b, .data$polity_code == "ESP-1800-2025")
  )
  expect_true(all(
    out_mixed$tier_b$pass[out_mixed$tier_b$polity_code == "ESP-1800-2025"]
  ))
  expect_false(any(
    out_mixed$tier_b$pass[out_mixed$tier_b$polity_code == "FRA-1945-2025"]
  ))
  expect_false(out_mixed$verdict[["tier_b"]])

  # Non-consecutive year gap before seam and negative share are classified, not bridged.
  sh_edge <- c1 |>
    dplyr::filter(!(.data$year == 1901L & .data$level_polity_code == "U01")) |>
    dplyr::mutate(
      share = dplyr::if_else(
        .data$year == 1902L & .data$level_polity_code == "U02",
        -0.05,
        .data$share
      )
    )
  out_edge <- suppressMessages(whep::seam_gate(sh_edge, sm_two[1L, ]))
  expect_identical(
    out_edge$tier_b$status[out_edge$tier_b$level_polity_code == "U01"],
    "no_previous_row"
  )
  expect_identical(
    out_edge$tier_b$status[out_edge$tier_b$level_polity_code == "U02"],
    "zero_share"
  )

  # Single-row shares_backcast succeeds cleanly across all tiers.
  one_row <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = 15L,
    level_polity_code = "U01",
    year = 1900L,
    share = 1.0,
    treatment = "observed"
  )
  one_sm <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = 15L,
    seam_year = 1900L,
    seam_kind = "start"
  )
  out_1 <- suppressMessages(whep::seam_gate(one_row, one_sm))
  expect_true(out_1$tier_a$pass)
  expect_identical(out_1$tier_b$status, "no_previous_row")
  expect_identical(out_1$tier_b$basis, "vacuous_by_construction")
  expect_true(out_1$verdict[["overall"]])
})

test_that("tier B hold-out exercises mocked backcast_admin_shares, too_few_units, zero_share, and mixed series", {
  # 3-unit series -> below min_gated (4L) -> gate_status == "too_few_units".
  yrs <- 1900L:1925L
  sh_3 <- tidyr::expand_grid(unit = c("U1", "U2", "U3"), year = yrs) |>
    dplyr::mutate(
      polity_code = "ESP-1800-2025",
      level = 1L,
      item_prod_code = 15L,
      level_polity_code = .data$unit,
      share = dplyr::case_when(
        .data$unit == "U1" ~ 0.2 + 0.01 * ((.data$year %% 3L) - 1),
        .data$unit == "U2" ~ 0.3 - 0.01 * ((.data$year %% 3L) - 1),
        .default = 0.5
      ),
      treatment = "observed",
      indicator_used = "area_harvested",
      treatment_year = "observed"
    ) |>
    dplyr::select(-"unit")
  ext_3 <- sh_3 |>
    dplyr::transmute(
      polity_code = .data$polity_code,
      level = .data$level,
      level_polity_code = .data$level_polity_code,
      year = .data$year,
      extent_ha = .data$share * 1000
    )
  sm_3 <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = 15L,
    seam_year = 1900L,
    seam_kind = "start"
  )

  seen <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    backcast_admin_shares = function(shares, extent, seam, custom_flag = NULL) {
      seen$custom_flag <- custom_flag
      seen$anchor <- unique(seam$t0)
      withheld <- shares |>
        dplyr::filter(.data$year < unique(seam$t0)) |>
        dplyr::mutate(
          treatment = "backcast_t0_geometry",
          share = dplyr::if_else(
            .data$level_polity_code == "U1" & .data$year == 1900L,
            0,
            .data$share * 1.01
          )
        )
      list(shares = withheld)
    },
    .package = "whep"
  )

  out_m <- suppressMessages(whep::seam_gate(
    sh_3,
    sm_3,
    holdout = list(extent = ext_3, args = list(custom_flag = "verified")),
    tolerances = whep::seam_gate_tolerances(holdout_k = 3L, min_reference = 10L)
  ))
  expect_identical(seen$custom_flag, "verified")
  expect_identical(seen$anchor, 1903L)
  expect_identical(unique(out_m$tier_b_holdout$n_units_gated), 3L)
  expect_identical(unique(out_m$tier_b_holdout$gate_status), "too_few_units")
  expect_true(all(is.na(out_m$tier_b_holdout$pass)))
  expect_true(any(out_m$tier_b_holdout$status == "zero_share"))
  expect_setequal(unique(out_m$tier_b_holdout$horizon), 1L:3L)

  # Mixed short + long series in one call: short gets not_applicable_short_series.
  sh_short <- sh_3 |>
    dplyr::filter(.data$year <= 1902L) |>
    dplyr::mutate(item_prod_code = 44L)
  sm_both <- dplyr::bind_rows(
    sm_3,
    dplyr::mutate(sm_3, item_prod_code = 44L)
  )
  out_mix <- suppressMessages(whep::seam_gate(
    dplyr::bind_rows(sh_3, sh_short),
    sm_both,
    holdout = list(extent = ext_3),
    tolerances = whep::seam_gate_tolerances(holdout_k = 3L, min_reference = 10L)
  ))
  s_short <- dplyr::filter(out_mix$tier_b_holdout, .data$item_prod_code == 44L)
  expect_identical(s_short$status, "not_applicable_short_series")
  expect_identical(s_short$gate_status, "not_applicable")
})

test_that("tier C satisfies national-scale invariance, harvested_ha parity, Inf handling, and compartment keys", {
  sh <- gate_backcast_1890() |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  sm <- gate_seams() |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")

  # `harvested_ha` vs `rainfed_ha + irrigated_ha` exact parity.
  cel_split <- gate_cells() |>
    dplyr::mutate(
      polity_code = "ESP-1800-2025",
      irrigated_ha = .data$rainfed_ha * 0.25,
      rainfed_ha = .data$rainfed_ha * 0.75
    ) |>
    dplyr::select(-"area_code")
  cel_tot <- cel_split |>
    dplyr::mutate(harvested_ha = .data$rainfed_ha + .data$irrigated_ha) |>
    dplyr::select(-"rainfed_ha", -"irrigated_ha")

  out_split <- suppressMessages(whep::seam_gate(sh, sm, cells = cel_split))
  out_tot <- suppressMessages(whep::seam_gate(sh, sm, cells = cel_tot))
  expect_equal(out_tot$tier_c, out_split$tier_c, tolerance = 1e-12)

  # National-total scaling invariance: 5x national jump at seam leaves cell_share
  # unchanged and yields 0 flags.
  cel_splice <- cel_tot |>
    dplyr::mutate(
      harvested_ha = dplyr::if_else(
        .data$year >= 1900L,
        .data$harvested_ha * 5,
        .data$harvested_ha
      )
    )
  out_sp <- suppressMessages(whep::seam_gate(sh, sm, cells = cel_splice))
  expect_identical(out_sp$tier_c$n_flag_seam, 0L)
  expect_true(out_sp$tier_c$pass)

  # Inf harvested_ha warns and drops non-finite rows; all-NA yields seam_pair_not_scanned.
  cel_inf <- cel_tot
  cel_inf$harvested_ha[cel_inf$year == 1900L & cel_inf$lon == 10.25] <- Inf
  expect_warning(
    out_inf <- suppressMessages(whep::seam_gate(sh, sm, cells = cel_inf)),
    "missing or infinite"
  )
  expect_identical(out_inf$tier_c$n_series_seam, 5L)

  cel_allna <- dplyr::mutate(cel_tot, harvested_ha = NA_real_)
  expect_warning(
    out_allna <- suppressMessages(whep::seam_gate(sh, sm, cells = cel_allna)),
    "missing or infinite"
  )
  expect_identical(out_allna$tier_c$reason, "seam_pair_not_scanned")
  expect_true(is.na(out_allna$tier_c$pass))

  # All-zero harvested_ha in seam year does not crash.
  cel_zero <- cel_tot |>
    dplyr::mutate(
      harvested_ha = dplyr::if_else(.data$year == 1900L, 0, .data$harvested_ha)
    )
  out_zero <- suppressMessages(whep::seam_gate(sh, sm, cells = cel_zero))
  expect_identical(out_zero$tier_c$n_flag_seam, 0L)

  # `polycell_id` separates two compartments sharing (lon, lat).
  cel_pc <- dplyr::bind_rows(
    dplyr::mutate(cel_tot, polycell_id = "P1"),
    dplyr::mutate(cel_tot, polycell_id = "P2")
  )
  out_pc <- suppressMessages(whep::seam_gate(sh, sm, cells = cel_pc))
  expect_identical(out_pc$tier_c$n_series_seam, 12L)
})

test_that("seam_gate validates all bad arguments, handles 0-row/data.table inputs, and propagates restricted access", {
  # Exhaustive tolerance validation guards.
  expect_error(whep::seam_gate_tolerances(identity_rel = -1e-8))
  expect_error(whep::seam_gate_tolerances(identity_rel = Inf))
  expect_error(whep::seam_gate_tolerances(identity_floor = NA_real_))
  expect_error(whep::seam_gate_tolerances(binomial_sigma = -1))
  expect_error(whep::seam_gate_tolerances(min_reference = c(10, 20)))
  expect_error(whep::seam_gate_tolerances(cell_min_ha = "100"))
  expect_error(whep::seam_gate_tolerances(cell_excess = NaN))
  expect_error(whep::seam_gate_tolerances(reference_quantile = 0))
  expect_error(whep::seam_gate_tolerances(reference_quantile = NA_real_))
  expect_error(whep::seam_gate_tolerances(cell_ratio_bounds = c(1, 1)))
  expect_error(whep::seam_gate_tolerances(cell_ratio_bounds = c(-1, 2)))
  expect_error(whep::seam_gate_tolerances(cell_ratio_bounds = 1))
  expect_error(whep::seam_gate_tolerances(holdout_k = -1))
  expect_error(whep::seam_gate_tolerances(holdout_k = NA_real_))

  sh <- gate_backcast_1890() |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  sm <- gate_seams() |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  ext <- .seam1890_extent() |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")

  # Input contract errors.
  expect_error(
    whep::seam_gate(sh, sm, tolerances = "not_a_list"),
    "must be a list"
  )
  expect_error(
    whep::seam_gate(dplyr::mutate(sh, year = as.character(.data$year)), sm),
    "numeric"
  )
  expect_error(
    whep::seam_gate(
      sh,
      dplyr::mutate(sm, seam_year = as.character(.data$seam_year))
    ),
    "numeric"
  )
  expect_error(
    whep::seam_gate(
      sh,
      sm,
      holdout = list(extent = ext, args = list(1L))
    ),
    "named list"
  )
  expect_error(
    whep::seam_gate(
      sh,
      sm,
      holdout = list(extent = ext, args = list(shares = sh))
    ),
    "which the leg sets"
  )
  expect_error(
    whep::seam_gate(
      dplyr::select(sh, -"treatment_year"),
      sm,
      holdout = list(extent = ext)
    ),
    "missing column"
  )
  expect_error(
    whep::seam_gate(
      sh,
      sm,
      cells = dplyr::select(gate_cells(), -"crop_name")
    ),
    "missing column"
  )

  # 0-row shares + 0-row seams returns properly typed empty tiers and all-NA verdict.
  out_empty <- suppressMessages(whep::seam_gate(sh[0L, ], sm[0L, ]))
  expect_identical(nrow(out_empty$tier_a), 0L)
  expect_identical(nrow(out_empty$tier_b), 0L)
  expect_identical(nrow(out_empty$tier_b_holdout), 0L)
  expect_identical(nrow(out_empty$tier_c), 0L)
  expect_true(all(is.na(out_empty$verdict)))

  # data.table inputs are not mutated in place and match tibble results.
  cel <- gate_cells() |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")
  sh_dt <- data.table::as.data.table(sh)
  sm_dt <- data.table::as.data.table(sm)
  cel_dt <- data.table::as.data.table(cel)
  ext_dt <- data.table::as.data.table(ext)
  sh_snap <- data.table::copy(sh_dt)
  sm_snap <- data.table::copy(sm_dt)
  cel_snap <- data.table::copy(cel_dt)
  ext_snap <- data.table::copy(ext_dt)

  out_dt <- suppressMessages(whep::seam_gate(
    sh_dt,
    sm_dt,
    cells = cel_dt,
    holdout = list(extent = ext_dt)
  ))
  out_tb <- suppressMessages(whep::seam_gate(
    sh,
    sm,
    cells = cel,
    holdout = list(extent = ext)
  ))
  expect_identical(sh_dt, sh_snap)
  expect_identical(sm_dt, sm_snap)
  expect_identical(cel_dt, cel_snap)
  expect_identical(ext_dt, ext_snap)
  expect_identical(out_dt$verdict, out_tb$verdict)
  expect_equal(out_dt$tier_a, out_tb$tier_a, tolerance = 1e-12)
  expect_equal(out_dt$tier_c, out_tb$tier_c, tolerance = 1e-12)
  expect_identical(whep::whep_data_access(out_tb$tier_a), "unknown")

  # Restricted provenance propagates independently from shares, seams, and holdout$extent
  # (both native polity_code and legacy area_code inputs, even without data_access column).
  sh_r <- whep:::.mark_restricted_derived(sh)
  sm_r <- whep:::.mark_restricted_derived(sm)
  ext_r <- whep:::.mark_restricted_derived(ext)
  sh_leg_r <- whep:::.mark_restricted_derived(gate_backcast_1890())
  sm_leg <- gate_seams()

  for (res_out in list(
    suppressMessages(whep::seam_gate(sh_r, sm)),
    suppressMessages(whep::seam_gate(sh, sm_r)),
    suppressMessages(whep::seam_gate(sh, sm, holdout = list(extent = ext_r))),
    suppressMessages(whep::seam_gate(sh_leg_r, sm_leg))
  )) {
    for (nm in c("tier_a", "tier_b", "tier_b_holdout", "tier_c")) {
      expect_identical(whep::whep_data_access(res_out[[nm]]), "restricted")
    }
  }
})

test_that("BUG-ASG-1: seam_gate_tolerances rejects non-finite holdout_k and cell_ratio_bounds", {
  expect_error(whep::seam_gate_tolerances(holdout_k = Inf))
  expect_error(whep::seam_gate_tolerances(holdout_k = -Inf))
  expect_error(whep::seam_gate_tolerances(holdout_k = 1e12))
  expect_error(whep::seam_gate_tolerances(cell_ratio_bounds = c(0.5, Inf)))
  expect_error(whep::seam_gate_tolerances(cell_ratio_bounds = c(0.5, NaN)))
})

test_that("BUG-ASG-2: min_gated solves above 1000L and NA min_gated withholds verdict", {
  tol_dyad <- whep::seam_gate_tolerances(
    reference_quantile = 1 - 1 / 2048,
    binomial_sigma = 0
  )
  expect_identical(tol_dyad$min_gated, 2048L)

  tol_hi <- whep::seam_gate_tolerances(
    reference_quantile = 0.9999,
    binomial_sigma = 0
  )
  expect_false(is.na(tol_hi$min_gated))
  expect_gt(tol_hi$min_gated, 1000L)
  expect_gt(
    1 / (tol_hi$min_gated - 1L),
    whep:::.sg_binomial_band(tol_hi$min_gated - 1L, tol_hi)
  )
  expect_lte(
    1 / tol_hi$min_gated,
    whep:::.sg_binomial_band(tol_hi$min_gated, tol_hi)
  )

  sh_2u <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = 15L,
    level_polity_code = rep(c("U1", "U2"), each = 20L),
    year = rep(seq.int(1900L, 1919L), times = 2L),
    share = rep(c(0.4, 0.6), each = 20L) + rep(c(0.01, -0.01), 20L),
    treatment = "observed"
  )
  sh_2u$share[sh_2u$year == 1910L] <- c(0.8, 0.2)
  sm_2u <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = 15L,
    seam_year = 1910L,
    seam_kind = "source_switch"
  )
  out_hi <- suppressMessages(whep::seam_gate(
    sh_2u,
    sm_2u,
    tolerances = tol_hi
  ))
  expect_identical(unique(out_hi$tier_b$gate_status), "too_few_pairs")
  expect_true(all(is.na(out_hi$tier_b$pass)))

  tol_ovf <- whep::seam_gate_tolerances(
    reference_quantile = 1 - 1e-12,
    binomial_sigma = 0
  )
  expect_true(is.na(tol_ovf$min_gated))
  out_ovf <- suppressMessages(whep::seam_gate(
    sh_2u,
    sm_2u,
    tolerances = tol_ovf
  ))
  expect_identical(unique(out_ovf$tier_b$gate_status), "too_few_pairs")
  expect_true(all(is.na(out_ovf$tier_b$pass)))

  sh_ho <- dplyr::mutate(
    sh_2u,
    indicator_used = "area_harvested",
    treatment_year = "observed"
  )
  ext_ho <- dplyr::transmute(
    sh_ho,
    polity_code = .data$polity_code,
    level = .data$level,
    level_polity_code = .data$level_polity_code,
    year = .data$year,
    extent_ha = .data$share * 1000
  )
  sm_ho <- dplyr::mutate(sm_2u, seam_year = 1900L, seam_kind = "start")
  tol_ho_ovf <- whep::seam_gate_tolerances(
    reference_quantile = 1 - 1e-12,
    binomial_sigma = 0,
    holdout_k = 3L,
    min_reference = 10L
  )
  out_ho_ovf <- suppressMessages(whep::seam_gate(
    sh_ho,
    sm_ho,
    holdout = list(extent = ext_ho),
    tolerances = tol_ho_ovf
  ))
  expect_identical(
    unique(out_ho_ovf$tier_b_holdout$gate_status),
    "too_few_units"
  )
  expect_true(all(is.na(out_ho_ovf$tier_b_holdout$pass)))
})

test_that("BUG-ASG-3: Inf shares do not poison q_reference or misclassify as zero_share", {
  expect_true(all(is.na(whep:::.sg_log_ratio(
    c(Inf, 0.5, Inf, -Inf),
    c(0.5, Inf, Inf, 0.5)
  ))))
  sh_2u <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = 15L,
    level_polity_code = rep(c("U1", "U2"), each = 20L),
    year = rep(seq.int(1900L, 1919L), times = 2L),
    share = rep(c(0.4, 0.6), each = 20L) + rep(c(0.01, -0.01), 20L),
    treatment = "observed"
  )
  sm_2u <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = 15L,
    seam_year = 1910L,
    seam_kind = "source_switch"
  )
  sh_inf_ref <- sh_2u
  sh_inf_ref$share[
    sh_inf_ref$year == 1905L & sh_inf_ref$level_polity_code == "U1"
  ] <- Inf
  out_inf_ref <- suppressMessages(whep::seam_gate(sh_inf_ref, sm_2u))
  expect_true(all(is.finite(out_inf_ref$tier_b$q_reference)))

  sh_inf_seam <- sh_2u
  sh_inf_seam$share[
    sh_inf_seam$year %in%
      c(1909L, 1910L) &
      sh_inf_seam$level_polity_code == "U1"
  ] <- Inf
  out_inf_seam <- suppressMessages(whep::seam_gate(sh_inf_seam, sm_2u))
  u1_row <- dplyr::filter(
    out_inf_seam$tier_b,
    .data$level_polity_code == "U1"
  )
  expect_identical(u1_row$status, "na_share")
  expect_true(is.na(u1_row$log_ratio))
  expect_true(is.na(u1_row$beyond_quantile))
})

test_that("BUG-ASG-4: NA or non-finite year / seam_year aborts loudly", {
  sh_nayr <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = 15L,
    level_polity_code = rep(c("U1", "U2"), each = 3L),
    year = c(NA_integer_, 1901L, 1902L, 1900L, 1901L, 1902L),
    share = rep(c(0.4, 0.6), each = 3L),
    treatment = "observed"
  )
  sh_ok <- dplyr::mutate(sh_nayr, year = rep(seq.int(1900L, 1902L), times = 2L))
  sm_ok <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = 15L,
    seam_year = 1900L,
    seam_kind = "start"
  )
  expect_error(whep::seam_gate(sh_nayr, sm_ok), "finite numeric")
  expect_error(
    whep::seam_gate(
      dplyr::mutate(sh_nayr, year = c(Inf, 1901, 1902, 1900, 1901, 1902)),
      sm_ok
    ),
    "finite numeric"
  )
  expect_error(
    whep::seam_gate(
      sh_ok,
      dplyr::mutate(sm_ok, seam_year = NA_integer_)
    ),
    "finite numeric"
  )
  expect_error(
    whep::seam_gate(
      sh_ok,
      dplyr::mutate(sm_ok, seam_year = Inf)
    ),
    "finite numeric"
  )
})

test_that("BUG-ASG-5: character item_prod_code works with empty tier prototypes", {
  sh_chr <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = "15",
    level_polity_code = rep(c("U1", "U2"), each = 3L),
    year = rep(seq.int(1900L, 1902L), times = 2L),
    share = rep(c(0.4, 0.6), each = 3L),
    treatment = "observed",
    indicator_used = "area_harvested",
    treatment_year = "observed"
  )
  sm_chr_sw <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = "15",
    seam_year = 1901L,
    seam_kind = "source_switch"
  )
  out_chr_sw <- suppressMessages(whep::seam_gate(sh_chr, sm_chr_sw))
  expect_identical(
    typeof(out_chr_sw$tier_b_holdout$item_prod_code),
    "character"
  )
  expect_identical(nrow(out_chr_sw$tier_b_holdout), 0L)

  out_chr_0sm <- suppressMessages(whep::seam_gate(sh_chr, sm_chr_sw[0L, ]))
  expect_identical(typeof(out_chr_0sm$tier_b$item_prod_code), "character")
  expect_identical(nrow(out_chr_0sm$tier_b), 0L)

  out_chr_0all <- suppressMessages(whep::seam_gate(
    sh_chr[0L, ],
    sm_chr_sw[0L, ]
  ))
  expect_identical(typeof(out_chr_0all$tier_a$item_prod_code), "character")
  expect_identical(typeof(out_chr_0all$tier_b$item_prod_code), "character")
  expect_identical(
    typeof(out_chr_0all$tier_b_holdout$item_prod_code),
    "character"
  )

  sh_chr_ho <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = "15",
    level_polity_code = rep(c("U1", "U2"), each = 20L),
    year = rep(seq.int(1900L, 1919L), times = 2L),
    share = rep(c(0.4, 0.6), each = 20L) + rep(c(0.01, -0.01), 20L),
    treatment = "observed",
    indicator_used = "area_harvested",
    treatment_year = "observed"
  )
  ext_ho <- dplyr::transmute(
    sh_chr_ho,
    polity_code = .data$polity_code,
    level = .data$level,
    level_polity_code = .data$level_polity_code,
    year = .data$year,
    extent_ha = .data$share * 1000
  )
  sm_chr_ho <- dplyr::mutate(sm_chr_sw, seam_year = 1900L, seam_kind = "start")
  out_chr_ho <- suppressMessages(whep::seam_gate(
    sh_chr_ho,
    sm_chr_ho,
    holdout = list(extent = ext_ho),
    tolerances = whep::seam_gate_tolerances(holdout_k = 3L, min_reference = 10L)
  ))
  expect_identical(
    typeof(out_chr_ho$tier_b_holdout$item_prod_code),
    "character"
  )
})

test_that("BUG-ASG-6: unnamed or partially named tolerances list aborts loudly", {
  sh_min <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = 15L,
    level_polity_code = rep(c("U1", "U2"), each = 3L),
    year = rep(seq.int(1900L, 1902L), times = 2L),
    share = rep(c(0.4, 0.6), each = 3L),
    treatment = "observed"
  )
  sm_min <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = 15L,
    seam_year = 1900L,
    seam_kind = "start"
  )
  expect_error(
    whep:::.sg_validate_tolerances(list(1e-2)),
    "named list"
  )
  expect_error(
    whep:::.sg_validate_tolerances(list(identity_rel = 1e-6, 1e-2)),
    "named list"
  )
  expect_error(
    whep::seam_gate(sh_min, sm_min, tolerances = list(1e-2)),
    "named list"
  )
  expect_identical(
    whep:::.sg_validate_tolerances(list()),
    whep::seam_gate_tolerances()
  )
})

test_that("BUG-ASG-7: data.table inputs do not leak .internal.selfref onto returned tiers", {
  sh_dt <- data.table::data.table(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = 15L,
    level_polity_code = rep(c("U1", "U2"), each = 3L),
    year = rep(seq.int(1900L, 1902L), times = 2L),
    share = rep(c(0.4, 0.6), each = 3L),
    treatment = "observed"
  )
  sm_dt <- data.table::data.table(
    polity_code = "ESP-1800-2025",
    level = 1L,
    item_prod_code = 15L,
    seam_year = 1900L,
    seam_kind = "start"
  )
  out_dt <- suppressMessages(whep::seam_gate(sh_dt, sm_dt))
  for (nm in c("tier_a", "tier_b", "tier_b_holdout", "tier_c")) {
    expect_s3_class(out_dt[[nm]], "tbl_df")
    expect_null(attr(out_dt[[nm]], ".internal.selfref"))
  }
})
