# Complete a compact tibble of the varying columns onto the admin-shares
# contract, so each fixture below shows only what it is testing.
resolve_rows <- function(rows) {
  defaults <- tibble::tibble(
    area_code = 840L,
    level = 1L,
    indicator_used = "area_harvested",
    nuts_version = NA_character_,
    concept_break = FALSE,
    source_version = NA_character_,
    recorded_at = "2026-01-01T00:00:00Z",
    treatment_year = "observed",
    value_flag = NA_character_,
    share = NA_real_
  )
  absent <- setdiff(names(defaults), names(rows))
  rows |>
    dplyr::bind_cols(defaults[absent]) |>
    dplyr::mutate(
      source_native_id = level_polity_code,
      source_native_name = level_polity_code,
      source_id = source
    ) |>
    whep::ensure_columns(whep::admin_shares_prototype())
}

# Two sibling units of one source, for one container-item-year.
two_units <- function(
  source,
  tier,
  grain,
  years,
  area_code = 840L,
  item_prod_code = 15L,
  indicator = "area_harvested",
  nuts_version = NA_character_
) {
  tidyr::crossing(
    year = as.integer(years),
    level_polity_code = paste0(source, c("-U1", "-U2"))
  ) |>
    dplyr::mutate(
      area_code = area_code,
      item_prod_code = item_prod_code,
      indicator_used = indicator,
      nuts_version = nuts_version,
      source = source,
      tier = as.integer(tier),
      grain = grain,
      value = 100
    ) |>
    resolve_rows()
}

# One year of the seam series below, with its own reporting-unit set.
seam_year_rows <- function(year, source, tier, grain, nuts, indicator, units) {
  tibble::tibble(
    area_code = 76L,
    item_prod_code = 15L,
    year = as.integer(year),
    source = source,
    tier = as.integer(tier),
    grain = grain,
    nuts_version = nuts,
    indicator_used = indicator,
    level_polity_code = units,
    value = 100
  )
}

# One container-item series carrying every seam kind exactly once.
seam_series <- function() {
  pair <- c("U1", "U2")
  trio <- c("U1", "U2", "U3")
  dplyr::bind_rows(
    seam_year_rows(1990, "S1", 1, "admin1", NA, "area_harvested", pair),
    seam_year_rows(1991, "S1", 1, "admin1", NA, "area_harvested", trio),
    seam_year_rows(1992, "S2", 1, "admin1", "2016", "area_harvested", trio),
    seam_year_rows(1993, "S3", 2, "admin2", "2016", "area_harvested", trio),
    seam_year_rows(1994, "S4", 1, "admin2", "2016", "production", trio)
  ) |>
    dplyr::mutate(nuts_version = as.character(nuts_version)) |>
    resolve_rows()
}

# Two containers, each with two competing sources, so a change confined to
# one container can be diffed against the other.
two_containers <- function() {
  dplyr::bind_rows(
    two_units("A_source", 1L, "admin1", 2000:2002, area_code = 840L),
    two_units("B_source", 3L, "admin1", 2000:2002, area_code = 840L),
    two_units("A_source", 1L, "admin1", 2000:2002, area_code = 724L),
    two_units("B_source", 3L, "admin1", 2000:2002, area_code = 724L)
  )
}

admin_shares_key <- function() {
  c(
    "area_code",
    "level_polity_code",
    "level",
    "item_prod_code",
    "indicator_used",
    "year"
  )
}

# The three invariants this task is judged on, asserted together so every
# fixture below can call them.
expect_resolution_invariants <- function(input, resolved) {
  contract <- names(whep::admin_shares_prototype())
  parts <- nrow(resolved$shares) +
    nrow(resolved$dropped) +
    nrow(resolved$excluded)
  testthat::expect_equal(parts, nrow(input))

  winners_key <- resolved$shares[, admin_shares_key()]
  testthat::expect_equal(nrow(dplyr::distinct(winners_key)), nrow(winners_key))

  expected <- dplyr::semi_join(
    input,
    resolved$shares,
    by = c(admin_shares_key(), "source")
  )
  testthat::expect_equal(resolved$shares[, contract], expected)
}

test_that("the shipped fixture resolves as a single candidate throughout", {
  fixture <- .level1_admin_shares()
  resolved <- whep::resolve_admin_shares(fixture)

  expect_named(
    resolved,
    c("shares", "seams", "coverage", "excluded", "dropped")
  )
  expect_equal(nrow(resolved$shares), nrow(fixture))
  expect_equal(nrow(resolved$dropped), 0L)
  expect_equal(nrow(resolved$excluded), 0L)
  expect_setequal(resolved$shares$resolution_rule, "single_candidate")
  expect_equal(resolved$shares$resolved_source, resolved$shares$source)
  expect_equal(resolved$shares$resolved_tier, resolved$shares$tier)
  expect_equal(resolved$shares$resolved_grain, resolved$shares$grain)
  expect_resolution_invariants(fixture, resolved)
})

test_that("the coverage report counts the fixture's reporting units", {
  resolved <- whep::resolve_admin_shares(.level1_admin_shares())
  coverage <- resolved$coverage

  expect_equal(names(coverage), names(whep:::.admin_coverage_prototype()))
  expect_equal(nrow(coverage), 6L)
  expect_equal(coverage$year, rep(1974:1976, times = 2))
  expect_equal(coverage$n_units_reporting, rep(c(1L, 2L, 2L), times = 2))
  expect_equal(coverage$reporting_units[1], "A-A1-1900-2100")
  expect_equal(
    coverage$reporting_units[2],
    "A-A1-1900-2100|A-A2-1975-2100"
  )
  expect_equal(coverage$coverage_change, rep(c(FALSE, TRUE, FALSE), times = 2))
  expect_setequal(coverage$resolved_indicator, "area_harvested")
})

test_that("A2 entering at 1975 is a coverage-change seam, and 1974 a start", {
  resolved <- whep::resolve_admin_shares(.level1_admin_shares())
  seams <- resolved$seams

  expect_equal(names(seams), names(whep:::.admin_seams_prototype()))
  expect_equal(nrow(seams), 4L)
  expect_setequal(seams$seam_kind, c("start", "coverage_change"))
  starts <- dplyr::filter(seams, seam_kind == "start")
  expect_setequal(starts$seam_year, 1974L)
  expect_true(all(is.na(starts$previous_year)))
  expect_setequal(starts$value_to, "fixture")
  changes <- dplyr::filter(seams, seam_kind == "coverage_change")
  expect_setequal(changes$seam_year, 1975L)
  expect_setequal(changes$previous_year, 1974L)
  expect_setequal(changes$value_from, "A-A1-1900-2100")
  expect_setequal(changes$value_to, "A-A1-1900-2100|A-A2-1975-2100")
})

test_that("tier 1 beats tier 3 at equal grain, and at finer grain", {
  equal_grain <- dplyr::bind_rows(
    two_units("public_t1", 1L, "admin1", 2000:2002),
    two_units("panel_t3", 3L, "admin1", 2000:2002)
  )
  resolved <- whep::resolve_admin_shares(equal_grain)

  expect_setequal(resolved$shares$resolved_source, "public_t1")
  expect_setequal(resolved$shares$resolution_rule, "tier")
  expect_setequal(resolved$dropped$source, "panel_t3")
  expect_setequal(resolved$dropped$drop_reason, "tier")
  expect_resolution_invariants(equal_grain, resolved)

  finer_public <- dplyr::bind_rows(
    two_units("public_t1", 1L, "admin2", 2000:2002),
    two_units("panel_t3", 3L, "admin1", 2000:2002)
  )
  finer <- whep::resolve_admin_shares(finer_public)
  expect_setequal(finer$shares$resolved_source, "public_t1")
  expect_setequal(finer$shares$resolution_rule, "grain")
})

test_that("grain beats tier where the lower tier is coarser", {
  input <- dplyr::bind_rows(
    two_units("public_t1", 1L, "admin1", 2000:2002),
    two_units("panel_t3", 3L, "admin2", 2000:2002)
  )
  resolved <- whep::resolve_admin_shares(input)

  expect_setequal(resolved$shares$resolved_source, "panel_t3")
  expect_setequal(resolved$shares$resolved_grain, "admin2")
  expect_setequal(resolved$shares$resolved_tier, 3L)
  expect_setequal(resolved$shares$resolution_rule, "grain")
  expect_setequal(resolved$dropped$drop_reason, "grain")
  expect_resolution_invariants(input, resolved)
})

test_that("Spain post-2000 resolves to the NUTS-3 tier-2 provinces", {
  spain <- dplyr::bind_rows(
    two_units(
      "Eurostat_apro_cpshr",
      1L,
      "admin1",
      2000:2005,
      area_code = 724L,
      nuts_version = "2021"
    ),
    two_units(
      "ES_provinces_nuts3",
      2L,
      "admin2",
      2000:2005,
      area_code = 724L,
      nuts_version = "2016"
    )
  )
  resolved <- whep::resolve_admin_shares(spain)

  expect_setequal(resolved$coverage$resolved_source, "ES_provinces_nuts3")
  expect_setequal(resolved$coverage$resolved_tier, 2L)
  expect_setequal(resolved$coverage$resolved_grain, "admin2")
  expect_setequal(resolved$coverage$resolution_rule, "grain")
  expect_setequal(resolved$coverage$resolved_nuts_version, "2016")
  expect_setequal(resolved$dropped$source, "Eurostat_apro_cpshr")
  expect_equal(nrow(resolved$seams), 1L)
  expect_equal(resolved$seams$seam_kind, "start")
  expect_resolution_invariants(spain, resolved)
})

test_that("the run-length tie-break is local to the year in question", {
  # alpha is present 1990:2000 except 1998, so its runs are 1990-1997 (8)
  # and 1999-2000 (2); beta is present 1996:1999 (4) and 2005 (1).
  input <- dplyr::bind_rows(
    two_units("alpha_src", 2L, "admin1", setdiff(1990:2000, 1998)),
    two_units("beta_src", 2L, "admin1", c(1996:1999, 2005L))
  )
  resolved <- whep::resolve_admin_shares(input)
  by_year <- resolved$coverage |>
    dplyr::select(year, resolved_source, resolution_rule)

  expect_equal(
    dplyr::filter(by_year, year == 1996L)$resolved_source,
    "alpha_src"
  )
  expect_equal(
    dplyr::filter(by_year, year == 1996L)$resolution_rule,
    "run_length"
  )
  expect_equal(
    dplyr::filter(by_year, year == 1999L)$resolved_source,
    "beta_src"
  )
  expect_equal(
    dplyr::filter(by_year, year == 1999L)$resolution_rule,
    "run_length"
  )
  expect_equal(
    dplyr::filter(by_year, year == 1994L)$resolution_rule,
    "single_candidate"
  )
  expect_equal(
    dplyr::filter(by_year, year == 2005L)$resolved_source,
    "beta_src"
  )
  expect_setequal(
    dplyr::filter(resolved$dropped, year == 1996L)$drop_reason,
    "run_length"
  )
  expect_setequal(
    dplyr::filter(resolved$dropped, year == 1996L)$source,
    "beta_src"
  )
  expect_resolution_invariants(input, resolved)
})

test_that("each change of resolved source is a seam", {
  input <- dplyr::bind_rows(
    two_units("alpha_src", 2L, "admin1", setdiff(1990:2000, 1998)),
    two_units("beta_src", 2L, "admin1", c(1996:1999, 2005L))
  )
  seams <- whep::resolve_admin_shares(input)$seams

  # 1998 is alpha's gap year, so beta stands alone there; 2000 is beta's,
  # and 2005 is beta's isolated late year.
  switches <- dplyr::filter(seams, seam_kind == "source_switch")
  expect_equal(switches$seam_year, c(1998L, 2000L, 2005L))
  expect_equal(switches$value_from, c("alpha_src", "beta_src", "alpha_src"))
  expect_equal(switches$value_to, c("beta_src", "alpha_src", "beta_src"))
  expect_equal(switches$previous_year, c(1997L, 1999L, 2000L))
  expect_equal(dplyr::filter(seams, seam_kind == "start")$seam_year, 1990L)
})

test_that("an unbroken tie falls to the source name, and warns", {
  input <- dplyr::bind_rows(
    two_units("zeta_src", 2L, "admin1", 2000:2001),
    two_units("alpha_src", 2L, "admin1", 2000:2001)
  )

  expect_warning(
    resolved <- whep::resolve_admin_shares(input),
    "tied on grain"
  )
  expect_setequal(resolved$shares$resolved_source, "alpha_src")
  expect_setequal(resolved$shares$resolution_rule, "source_name")
  expect_setequal(resolved$dropped$drop_reason, "source_name")
  expect_resolution_invariants(input, resolved)
})

test_that("the tie warning names both tied sources", {
  input <- dplyr::bind_rows(
    two_units("zeta_src", 2L, "admin1", 2000:2001),
    two_units("alpha_src", 2L, "admin1", 2000:2001)
  )

  expect_warning(whep::resolve_admin_shares(input), "alpha_src")
  expect_warning(whep::resolve_admin_shares(input), "zeta_src")
})

test_that("every seam kind fires where the series changes", {
  input <- seam_series()
  seams <- whep::resolve_admin_shares(input)$seams
  fired <- seams |>
    dplyr::select(seam_kind, seam_year) |>
    dplyr::arrange(seam_kind, seam_year)

  expect_setequal(
    unique(fired$seam_kind),
    c(
      "start",
      "coverage_change",
      "source_switch",
      "grain_switch",
      "nuts_version_switch",
      "indicator_switch"
    )
  )
  expect_equal(dplyr::filter(fired, seam_kind == "start")$seam_year, 1990L)
  expect_equal(
    dplyr::filter(fired, seam_kind == "coverage_change")$seam_year,
    1991L
  )
  expect_equal(
    dplyr::filter(fired, seam_kind == "source_switch")$seam_year,
    c(1992L, 1993L, 1994L)
  )
  expect_equal(
    dplyr::filter(fired, seam_kind == "nuts_version_switch")$seam_year,
    1992L
  )
  expect_equal(
    dplyr::filter(fired, seam_kind == "grain_switch")$seam_year,
    1993L
  )
  expect_equal(
    dplyr::filter(fired, seam_kind == "indicator_switch")$seam_year,
    1994L
  )
})

test_that("an override changes only the container it names", {
  input <- two_containers()
  base <- whep::resolve_admin_shares(input)
  overrides <- tibble::tibble(
    area_code = 840L,
    item_prod_code = NA_integer_,
    source = "B_source"
  )
  forced <- whep::resolve_admin_shares(input, overrides = overrides)

  expect_equal(
    dplyr::filter(forced$shares, area_code == 724L),
    dplyr::filter(base$shares, area_code == 724L)
  )
  expect_equal(
    dplyr::filter(forced$coverage, area_code == 724L),
    dplyr::filter(base$coverage, area_code == 724L)
  )
  expect_equal(
    dplyr::filter(forced$seams, area_code == 724L),
    dplyr::filter(base$seams, area_code == 724L)
  )
  changed <- dplyr::filter(forced$shares, area_code == 840L)
  expect_setequal(changed$resolved_source, "B_source")
  expect_setequal(changed$resolution_rule, "override")
  expect_setequal(
    dplyr::filter(forced$dropped, area_code == 840L)$drop_reason,
    "override"
  )
  expect_setequal(
    dplyr::filter(base$shares, area_code == 840L)$resolved_source,
    "A_source"
  )
  expect_resolution_invariants(input, forced)
})

test_that("an item-specific override beats a container-wide one", {
  input <- dplyr::bind_rows(
    two_containers(),
    two_units("A_source", 1L, "admin1", 2000L, item_prod_code = 44L),
    two_units("B_source", 3L, "admin1", 2000L, item_prod_code = 44L)
  )
  overrides <- tibble::tibble(
    area_code = c(840L, 840L),
    item_prod_code = c(NA_integer_, 44L),
    source = c("B_source", "A_source")
  )
  resolved <- whep::resolve_admin_shares(input, overrides = overrides)
  by_item <- dplyr::filter(resolved$coverage, area_code == 840L)

  expect_setequal(
    dplyr::filter(by_item, item_prod_code == 15L)$resolved_source,
    "B_source"
  )
  expect_setequal(
    dplyr::filter(by_item, item_prod_code == 44L)$resolved_source,
    "A_source"
  )
  expect_setequal(by_item$resolution_rule, "override")
})

test_that("overrides may omit item_prod_code entirely", {
  input <- two_containers()
  overrides <- tibble::tibble(area_code = 840L, source = "B_source")
  resolved <- whep::resolve_admin_shares(input, overrides = overrides)

  expect_setequal(
    dplyr::filter(resolved$shares, area_code == 840L)$resolved_source,
    "B_source"
  )
  expect_setequal(
    dplyr::filter(resolved$shares, area_code == 724L)$resolved_source,
    "A_source"
  )
})

test_that("an override may keep a coarser source over a finer one", {
  input <- dplyr::bind_rows(
    two_units("public_t1", 1L, "admin1", 2000:2001),
    two_units("panel_t3", 3L, "admin2", 2000:2001)
  )
  base <- whep::resolve_admin_shares(input)
  overrides <- tibble::tibble(
    area_code = 840L,
    item_prod_code = 15L,
    source = "public_t1"
  )
  forced <- whep::resolve_admin_shares(input, overrides = overrides)

  expect_setequal(base$coverage$resolved_source, "panel_t3")
  expect_setequal(forced$coverage$resolved_source, "public_t1")
  expect_setequal(forced$coverage$resolved_grain, "admin1")
  expect_setequal(forced$coverage$resolution_rule, "override")
  expect_resolution_invariants(input, forced)
})

test_that("an override on an uncontested group is still recorded", {
  input <- two_units("only_src", 2L, "admin1", 2000:2001)
  overrides <- tibble::tibble(
    area_code = 840L,
    item_prod_code = NA_integer_,
    source = "only_src"
  )
  resolved <- whep::resolve_admin_shares(input, overrides = overrides)

  expect_setequal(resolved$coverage$resolution_rule, "override")
  expect_setequal(
    whep::resolve_admin_shares(input)$coverage$resolution_rule,
    "single_candidate"
  )
})

test_that("an override that forces no winner warns", {
  input <- two_containers()
  overrides <- tibble::tibble(
    area_code = 840L,
    item_prod_code = NA_integer_,
    source = "C_source_typo"
  )

  expect_warning(
    resolved <- whep::resolve_admin_shares(input, overrides = overrides),
    "forced no winner"
  )
  expect_setequal(
    dplyr::filter(resolved$shares, area_code == 840L)$resolved_source,
    "A_source"
  )
})

test_that("an exclusion changes only the container-years it names", {
  input <- two_containers()
  base <- whep::resolve_admin_shares(input)
  held_out <- whep::resolve_admin_shares(
    input,
    constraint_exclude = list("840" = 2001:2002)
  )

  expect_equal(
    dplyr::filter(held_out$shares, area_code == 724L),
    dplyr::filter(base$shares, area_code == 724L)
  )
  expect_equal(
    dplyr::filter(held_out$coverage, area_code == 724L),
    dplyr::filter(base$coverage, area_code == 724L)
  )
  # Container 840 carries two sources x two units x two withheld years.
  expect_equal(nrow(held_out$excluded), 8L)
  expect_setequal(held_out$excluded$area_code, 840L)
  expect_setequal(held_out$excluded$year, 2001:2002)
  expect_equal(
    unique(dplyr::filter(held_out$shares, area_code == 840L)$year),
    2000L
  )
  expect_named(held_out$excluded, names(whep::admin_shares_prototype()))
  expect_resolution_invariants(input, held_out)
})

test_that("an excluded year is not evidence of a contiguous run", {
  # z_long_src runs 1990:2000 and wins 1998 on run length; withholding
  # 1993:1995, years only it covers, cuts that run to a_late_src's own.
  input <- dplyr::bind_rows(
    two_units("z_long_src", 2L, "admin1", 1990:2000),
    two_units("a_late_src", 2L, "admin1", 1996:2000)
  )
  base <- whep::resolve_admin_shares(input)
  at_base <- dplyr::filter(base$coverage, year == 1998L)
  expect_equal(at_base$resolved_source, "z_long_src")
  expect_equal(at_base$resolution_rule, "run_length")

  expect_warning(
    held_out <- whep::resolve_admin_shares(
      input,
      constraint_exclude = list("840" = 1993:1995)
    ),
    "tied on grain"
  )
  at_held_out <- dplyr::filter(held_out$coverage, year == 1998L)
  expect_equal(at_held_out$resolved_source, "a_late_src")
  expect_equal(at_held_out$resolution_rule, "source_name")
})

test_that("changing one container's tier changes only that container", {
  input <- two_containers()
  base <- whep::resolve_admin_shares(input)
  retiered <- input |>
    dplyr::mutate(
      tier = dplyr::if_else(
        area_code == 840L & source == "B_source",
        1L,
        tier
      )
    )
  # B_source now ties A_source on tier, grain and run length for 840, and
  # the name tie-break settles it; 724 is untouched.
  expect_warning(
    moved <- whep::resolve_admin_shares(retiered),
    "tied on grain"
  )

  expect_equal(
    dplyr::filter(moved$coverage, area_code == 724L),
    dplyr::filter(base$coverage, area_code == 724L)
  )
  expect_setequal(
    dplyr::filter(moved$coverage, area_code == 840L)$resolution_rule,
    "source_name"
  )
  expect_setequal(
    dplyr::filter(base$coverage, area_code == 840L)$resolution_rule,
    "tier"
  )
})

test_that("production loses to area, and yield never binds", {
  input <- dplyr::bind_rows(
    two_units("public_t1", 1L, "admin1", 2000:2001),
    two_units("public_t1", 1L, "admin1", 2000:2001, indicator = "production"),
    two_units("public_t1", 1L, "admin1", 2000:2001, indicator = "yield"),
    two_units("public_t1", 1L, "admin1", 2002L, indicator = "production")
  )
  resolved <- whep::resolve_admin_shares(input)

  expect_setequal(
    dplyr::filter(resolved$coverage, year < 2002L)$resolved_indicator,
    "area_harvested"
  )
  expect_setequal(
    dplyr::filter(resolved$coverage, year == 2002L)$resolved_indicator,
    "production"
  )
  expect_setequal(
    dplyr::filter(resolved$dropped, indicator_used == "yield")$drop_reason,
    "indicator_never_binds"
  )
  expect_setequal(
    dplyr::filter(
      resolved$dropped,
      indicator_used == "production" & year < 2002L
    )$drop_reason,
    "indicator_precedence"
  )
  expect_equal(
    dplyr::filter(resolved$seams, seam_kind == "indicator_switch")$seam_year,
    2002L
  )
  expect_resolution_invariants(input, resolved)
})

test_that("a non-observed row aborts before anything is resolved", {
  input <- two_units("public_t1", 1L, "admin1", 2000:2001) |>
    dplyr::mutate(
      treatment_year = dplyr::if_else(year == 2001L, "carried", treatment_year)
    )

  expect_error(
    whep::resolve_admin_shares(input),
    class = "whep_error_admin_not_observed"
  )
  expect_error(whep::resolve_admin_shares(input), "observed rows only")
})

test_that("a zero-row input returns the typed empty tables", {
  resolved <- whep::resolve_admin_shares(whep::admin_shares_prototype())

  expect_equal(
    vapply(resolved, nrow, integer(1)),
    c(shares = 0L, seams = 0L, coverage = 0L, excluded = 0L, dropped = 0L)
  )
  expect_equal(resolved$shares, whep:::.resolved_shares_prototype())
  expect_equal(resolved$dropped, whep:::.dropped_shares_prototype())
  expect_equal(resolved$coverage, whep:::.admin_coverage_prototype())
  expect_equal(resolved$seams, whep:::.admin_seams_prototype())
})

test_that("the winners' columns match the prototype the empty case returns", {
  resolved <- whep::resolve_admin_shares(.level1_admin_shares())

  expect_equal(
    names(resolved$shares),
    names(whep:::.resolved_shares_prototype())
  )
  expect_equal(
    vapply(resolved$shares, class, character(1)),
    vapply(whep:::.resolved_shares_prototype(), class, character(1))
  )
})

test_that("a source carrying two tiers in one group aborts", {
  input <- two_units("public_t1", 1L, "admin1", 2000L) |>
    dplyr::mutate(tier = c(1L, 3L))

  expect_error(
    whep::resolve_admin_shares(input),
    class = "whep_error_admin_tier_conflict"
  )
})

test_that("a mixed-grain candidate warns and keeps its finer units", {
  input <- two_units("public_t1", 1L, "admin1", 2000L) |>
    dplyr::mutate(grain = c("admin1", "admin2"))

  expect_warning(
    resolved <- whep::resolve_admin_shares(input),
    "more than one grain"
  )
  expect_equal(nrow(resolved$shares), 2L)
  expect_equal(resolved$coverage$resolved_grain, "admin1|admin2")
})

test_that("a mixed-grain candidate is ranked on its coarsest grain", {
  input <- dplyr::bind_rows(
    two_units("mixed_t1", 1L, "admin1", 2000L) |>
      dplyr::mutate(grain = c("admin1", "admin3")),
    two_units("even_t3", 3L, "admin2", 2000L)
  )

  expect_warning(
    resolved <- whep::resolve_admin_shares(input),
    "more than one grain"
  )
  expect_setequal(resolved$shares$resolved_source, "even_t3")
  expect_setequal(resolved$shares$resolution_rule, "grain")
})

test_that("a malformed constraint_exclude or overrides argument aborts", {
  input <- two_units("public_t1", 1L, "admin1", 2000L)

  expect_error(
    whep::resolve_admin_shares(input, constraint_exclude = list(1961:1989)),
    class = "whep_error_admin_exclude"
  )
  expect_error(
    whep::resolve_admin_shares(
      input,
      constraint_exclude = list(USA = 1961:1989)
    ),
    class = "whep_error_admin_exclude"
  )
  expect_error(
    whep::resolve_admin_shares(
      input,
      constraint_exclude = list("840" = "1961")
    ),
    class = "whep_error_admin_exclude"
  )
  expect_error(
    whep::resolve_admin_shares(
      input,
      overrides = tibble::tibble(area_code = 840L)
    ),
    class = "whep_error_admin_overrides"
  )
  expect_error(
    whep::resolve_admin_shares(
      input,
      overrides = tibble::tibble(
        area_code = c(840L, 840L),
        item_prod_code = NA_integer_,
        source = c("a", "b")
      )
    ),
    class = "whep_error_admin_overrides"
  )
})

test_that("an empty constraint_exclude list or override table withholds nothing", {
  input <- two_units("public_t1", 1L, "admin1", 2000:2001)
  base <- whep::resolve_admin_shares(input)

  expect_equal(
    whep::resolve_admin_shares(input, constraint_exclude = list()),
    base
  )
  expect_equal(
    whep::resolve_admin_shares(
      input,
      overrides = tibble::tibble(
        area_code = integer(),
        item_prod_code = integer(),
        source = character()
      )
    ),
    base
  )
})

test_that("a table that is not admin-shares shaped aborts", {
  expect_error(
    whep::resolve_admin_shares(tibble::tibble(area_code = 840L)),
    class = "whep_error_schema_violation"
  )
  expect_error(
    whep::resolve_admin_shares("not a table"),
    class = "whep_error_admin_resolve_input"
  )
})

# A seeded random candidate set: four sources with random tiers, grains
# and NUTS versions, ragged year coverage, three indicators (one of which
# never binds), two containers, two units per source.
random_shares <- function(seed) {
  withr::local_seed(seed)
  sources <- c("s_alpha", "s_beta", "s_gamma", "s_delta")
  properties <- tibble::tibble(
    source = sources,
    tier = sample(1:3, length(sources), replace = TRUE),
    grain = sample(
      c("admin1", "admin2", "admin3"),
      length(sources),
      replace = TRUE
    )
  )
  grid <- tidyr::crossing(
    area_code = c(724L, 840L),
    item_prod_code = c(15L, 44L),
    indicator_used = c("area_harvested", "production", "yield"),
    year = 1995:2005,
    source = sources,
    unit = 1:2
  )
  grid[stats::runif(nrow(grid)) < 0.55, ] |>
    dplyr::left_join(properties, by = "source") |>
    dplyr::mutate(
      level_polity_code = paste0(source, "-U", unit),
      value = stats::runif(dplyr::n(), 1, 100),
      nuts_version = sample(
        c(NA, "2016", "2021"),
        dplyr::n(),
        replace = TRUE
      )
    ) |>
    dplyr::select(-unit) |>
    resolve_rows()
}

expect_random_invariants <- function(seed) {
  input <- random_shares(seed)
  overrides <- tibble::tibble(
    area_code = 840L,
    item_prod_code = c(NA_integer_, 44L),
    source = c("s_beta", "s_gamma")
  )
  constraint_exclude <- list("724" = 1998:2000)
  resolve <- function() {
    suppressWarnings(
      whep::resolve_admin_shares(input, overrides, constraint_exclude)
    )
  }
  resolved <- resolve()

  expect_resolution_invariants(input, resolved)
  testthat::expect_true(all(
    resolved$shares$resolution_rule %in%
      c(
        "grain",
        "tier",
        "run_length",
        "override",
        "single_candidate",
        "source_name"
      )
  ))
  per_year <- resolved$shares |>
    dplyr::summarise(
      n_indicators = dplyr::n_distinct(indicator_used),
      .by = c(area_code, level, item_prod_code, year)
    )
  testthat::expect_setequal(per_year$n_indicators, 1L)
  per_group <- resolved$shares |>
    dplyr::summarise(
      n_sources = dplyr::n_distinct(source),
      .by = c(area_code, level, item_prod_code, indicator_used, year)
    )
  testthat::expect_setequal(per_group$n_sources, 1L)
  cov_key <- resolved$coverage[,
    c("area_code", "level", "item_prod_code", "year")
  ]
  testthat::expect_equal(nrow(dplyr::distinct(cov_key)), nrow(cov_key))
  testthat::expect_equal(resolved, resolve())
}

# Five seeds keep the suite quick; the same sweep was run over seeds
# 1:200 while developing this file, with no invariant violated.
test_that("the invariants hold across seeded random candidate sets", {
  purrr::walk(1:5, expect_random_invariants)
})

test_that("the contiguous run counts consecutive years around the year", {
  candidates <- tibble::tibble(
    polity_code = "USA-1959-2025",
    level = 1L,
    item_prod_code = 15L,
    species_group = NA_character_,
    indicator_used = "area_harvested",
    source = "s",
    year = c(1990L, 1991L, 1992L, 1995L, 1996L)
  )
  runs <- whep:::.add_admin_run_lengths(candidates)

  expect_equal(runs$run_length, c(3L, 3L, 3L, 2L, 2L))
})

testthat::test_that("not_shipped flags resolved rows of a withheld family", {
  shares <- .level1_admin_shares()
  out <- whep::resolve_admin_shares(shares, not_shipped = "fixture")
  testthat::expect_true("not_shipped" %in% names(out$coverage))
  testthat::expect_true(all(out$coverage$not_shipped))
  out2 <- whep::resolve_admin_shares(shares)
  testthat::expect_false(any(out2$coverage$not_shipped))
})

# --- T38: shares-only rows are ranked and carried ----------------------------
#
# The Latin American family is consented as DERIVED SHARES ONLY (T23,
# 2026-09-02), so `value` is absent on every one of its rows. Resolution
# ranks on indicator, grain, tier and run length, none of which reads
# `value`, so a shares-only candidate must compete and win on the same
# terms as a valued one -- and must arrive intact, still carrying no value.

# Two sibling units of one source that ships shares and no values.
two_share_units <- function(
  source,
  tier,
  grain,
  years,
  area_code = 19L,
  item_prod_code = 661L
) {
  tidyr::crossing(
    year = as.integer(years),
    level_polity_code = paste0(source, c("-U1", "-U2"))
  ) |>
    dplyr::mutate(
      area_code = area_code,
      item_prod_code = item_prod_code,
      indicator_used = "area_harvested",
      nuts_version = NA_character_,
      source = source,
      tier = as.integer(tier),
      grain = grain,
      value = NA_real_,
      share = dplyr::if_else(endsWith(level_polity_code, "-U1"), 0.6, 0.4)
    ) |>
    resolve_rows()
}

test_that("a shares-only candidate wins on grain and keeps no value", {
  rows <- dplyr::bind_rows(
    two_units(
      "Eurostat",
      1,
      "admin1",
      2000,
      area_code = 19L,
      item_prod_code = 661L
    ),
    two_share_units("admin-stats-latam", 3, "admin2", 2000)
  )

  resolved <- whep::resolve_admin_shares(rows)

  expect_equal(unique(resolved$shares$resolved_source), "admin-stats-latam")
  expect_equal(unique(resolved$coverage$resolution_rule), "grain")
  expect_true(all(is.na(resolved$shares$value)))
  expect_equal(sort(resolved$shares$share), c(0.4, 0.6))
  expect_equal(unique(resolved$dropped$source), "Eurostat")
})

test_that("a shares-only candidate can also lose, and is dropped whole", {
  rows <- dplyr::bind_rows(
    two_units(
      "ES_provinces",
      2,
      "admin2",
      2000,
      area_code = 19L,
      item_prod_code = 661L
    ),
    two_share_units("admin-stats-latam", 3, "admin1", 2000)
  )

  resolved <- whep::resolve_admin_shares(rows)

  expect_equal(unique(resolved$shares$resolved_source), "ES_provinces")
  expect_equal(unique(resolved$dropped$source), "admin-stats-latam")
  expect_true(all(is.na(resolved$dropped$value)))
})

test_that("a shares-only series is a run like any other", {
  # Run length is counted on years present, not on values present.
  rows <- dplyr::bind_rows(
    two_share_units("latam_long", 3, "admin1", 2000:2004),
    two_units(
      "rival_short",
      3,
      "admin1",
      2002,
      area_code = 19L,
      item_prod_code = 661L
    )
  )

  resolved <- whep::resolve_admin_shares(rows)

  won <- dplyr::filter(resolved$coverage, year == 2002L)
  expect_equal(won$resolved_source, "latam_long")
  expect_equal(won$resolution_rule, "run_length")
})

test_that("resolve_admin_shares aborts on a row with neither measurement", {
  rows <- two_share_units("admin-stats-latam", 3, "admin1", 2000)
  rows$share <- NA_real_

  expect_error(
    whep::resolve_admin_shares(rows),
    class = "whep_error_admin_no_measure"
  )
})

test_that("resolve_admin_shares aborts on a non-finite measurement", {
  # `is.na(NaN)` is TRUE, so without this rule a 0/0 artefact enters
  # resolution indistinguishable from the consented shares-only case and
  # wins or loses a container on a value nobody computed.
  rows <- two_share_units("admin-stats-latam", 3, "admin1", 2000)
  rows$value <- c(NaN, NaN)

  expect_error(
    whep::resolve_admin_shares(rows),
    class = "whep_error_admin_nonfinite"
  )
})

# --- Native polity_code execution and parity (Policy 11, #1674) --------------

test_that("resolve_admin_shares runs natively on polity_code with parity", {
  legacy_input <- dplyr::bind_rows(
    two_units("A_source", 1L, "admin1", 2000:2002, area_code = 231L),
    two_units("B_source", 3L, "admin1", 2000:2002, area_code = 231L),
    two_units("A_source", 1L, "admin1", 2000:2002, area_code = 203L),
    two_units("B_source", 3L, "admin2", 2000:2002, area_code = 203L)
  ) |>
    dplyr::mutate(
      share = value / sum(value),
      .by = c("area_code", "level", "item_prod_code", "source", "year")
    )
  code_map <- c("231" = "USA-1959-2025", "203" = "ESP-1800-2025")
  polity_input <- legacy_input |>
    dplyr::mutate(polity_code = unname(code_map[as.character(area_code)])) |>
    dplyr::relocate("polity_code", .before = 1L) |>
    dplyr::select(-"area_code")

  polity_overrides <- tibble::tibble(
    polity_code = "USA-1959-2025",
    item_prod_code = NA_integer_,
    source = "B_source"
  )
  legacy_overrides <- tibble::tibble(
    area_code = 231L,
    item_prod_code = NA_integer_,
    source = "B_source"
  )

  res_polity <- whep::resolve_admin_shares(
    polity_input,
    overrides = polity_overrides,
    constraint_exclude = list("ESP-1800-2025" = 2002L)
  )
  res_legacy <- whep::resolve_admin_shares(
    legacy_input,
    overrides = legacy_overrides,
    constraint_exclude = list("203" = 2002L)
  )

  for (nm in c("shares", "seams", "coverage", "excluded", "dropped")) {
    expect_false("area_code" %in% names(res_polity[[nm]]))
    expect_true("polity_code" %in% names(res_polity[[nm]]))
    expect_equal(nrow(res_polity[[nm]]), nrow(res_legacy[[nm]]))
  }

  # Exact parity on every non-territorial column after mapping area_code.
  as_polity <- function(tbl) {
    tbl |>
      dplyr::mutate(polity_code = unname(code_map[as.character(area_code)])) |>
      dplyr::relocate("polity_code", .before = 1L) |>
      dplyr::select(-"area_code")
  }
  expect_equal(res_polity$shares, as_polity(res_legacy$shares))
  expect_equal(res_polity$coverage, as_polity(res_legacy$coverage))
  expect_equal(res_polity$seams, as_polity(res_legacy$seams))
  expect_equal(res_polity$excluded, as_polity(res_legacy$excluded))
  expect_equal(res_polity$dropped, as_polity(res_legacy$dropped))

  # Share conservation: shares sum to 1 per (polity_code, year).
  sums <- res_polity$shares |>
    dplyr::summarise(
      share_sum = sum(share),
      .by = c("polity_code", "level", "item_prod_code", "year")
    )
  expect_equal(sums$share_sum, rep(1, nrow(sums)), tolerance = 1e-12)
})

test_that("zero-row polity_code input returns typed polity_code prototypes", {
  empty_polity <- whep::admin_shares_prototype() |>
    dplyr::mutate(polity_code = character(), .before = 1L) |>
    dplyr::select(-"area_code")

  resolved <- whep::resolve_admin_shares(empty_polity)
  expect_equal(
    vapply(resolved, nrow, integer(1)),
    c(shares = 0L, seams = 0L, coverage = 0L, excluded = 0L, dropped = 0L)
  )
  expect_equal(
    resolved$shares,
    whep:::.resolved_shares_prototype("polity_code")
  )
  expect_equal(
    resolved$dropped,
    whep:::.dropped_shares_prototype("polity_code")
  )
  expect_equal(
    resolved$coverage,
    whep:::.admin_coverage_prototype("polity_code")
  )
  expect_equal(
    resolved$seams,
    whep:::.admin_seams_prototype("polity_code")
  )
})

test_that("legacy area_code spanning a polity split resolves per historical polity", {
  # Germany (FAOSTAT area_code 79) transitions from DEU-1949-1990 to
  # DEU-1990-2025 in 1991: internal resolution keeps the two polities separate
  # so a run or seam does not bleed across the historical boundary, while a
  # legacy area_code override applies cleanly to both polities.
  deu_input <- dplyr::bind_rows(
    two_units("A_src", 1L, "admin1", c(1989L, 1990L, 1991L), area_code = 79L),
    two_units("B_src", 3L, "admin1", c(1989L, 1990L, 1991L), area_code = 79L)
  )
  res <- whep::resolve_admin_shares(
    deu_input,
    overrides = tibble::tibble(area_code = 79L, source = "B_src")
  )
  expect_setequal(res$shares$resolved_source, "B_src")
  expect_setequal(res$shares$resolution_rule, "override")
  # Two distinct start seams: 1989 (DEU-1949-1990) and 1990 (DEU-1990-2025).
  starts <- dplyr::filter(res$seams, seam_kind == "start")
  expect_equal(sort(starts$seam_year), c(1989L, 1990L))
})

test_that("resolve_admin_shares preserves restricted provenance and handles multi-value coverage without selfref leak", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  base_rows <- two_units(
    "Eurostat_apro_cpshr",
    1L,
    "admin1",
    c(2000L, 2001L),
    nuts = "2021"
  )
  # Mixed grain and nuts_version within one candidate group exercises the
  # multi-value coverage collapse branch.
  mixed <- base_rows
  mixed$grain[2L] <- "admin2"
  mixed$nuts_version[2L] <- "2016"

  res_plain <- suppressWarnings(whep::resolve_admin_shares(mixed))
  for (nm in names(res_plain)) {
    expect_null(attr(res_plain[[nm]], ".internal.selfref"))
    expect_equal(whep::whep_data_access(res_plain[[nm]]), "unknown")
  }
  expect_equal(res_plain$coverage$resolved_grain[[1L]], "admin1|admin2")
  expect_equal(res_plain$coverage$resolved_nuts_version[[1L]], "2016|2021")

  res_restricted <- suppressWarnings(
    whep::resolve_admin_shares(mark_res(mixed))
  )
  for (nm in names(res_restricted)) {
    expect_null(attr(res_restricted[[nm]], ".internal.selfref"))
    expect_equal(whep::whep_data_access(res_restricted[[nm]]), "restricted")
  }
})

# --- Offline invariants and edge cases ---------------------------------------

.asr_polity_rows <- function(
  polity_code = "ESP-1800-2025",
  year = 2010L,
  source = "S1",
  tier = 1L,
  grain = "admin1",
  indicator = "area_harvested",
  item_prod_code = 15L,
  species_group = NA_character_,
  units = c("U1", "U2"),
  value = c(100, 200),
  share = c(1 / 3, 2 / 3),
  nuts_version = NA_character_
) {
  tibble::tibble(
    polity_code = polity_code,
    level_polity_code = units,
    level = 1L,
    item_prod_code = as.integer(item_prod_code),
    species_group = as.character(species_group),
    indicator_used = indicator,
    year = as.integer(year),
    value = as.numeric(value),
    share = as.numeric(share),
    source = source,
    tier = as.integer(tier),
    grain = grain,
    concept_break = FALSE,
    nuts_version = as.character(nuts_version),
    source_native_id = units,
    source_native_name = units,
    source_id = source,
    source_version = NA_character_,
    recorded_at = "2026-01-01T00:00:00Z",
    treatment_year = "observed",
    treatment_value = NA_character_,
    value_flag = NA_character_
  )
}

testthat::test_that("full indicator precedence ladder conserves rows and emits switches", {
  ladder <- c(
    "area_harvested",
    "area_planted_or_sown",
    "area_main",
    "area_cultivated",
    "production"
  )
  # Year 2001 carries all 5 binding indicators + yield; each subsequent year
  # peels off the highest remaining indicator so every rank wins in turn.
  parts <- purrr::map(seq_along(ladder), function(k) {
    yr <- 2000L + k
    inds <- c(ladder[k:length(ladder)], "yield")
    purrr::map(inds, function(ind) {
      .asr_polity_rows(
        year = yr,
        source = paste0("src_", ind),
        indicator = ind
      )
    }) |>
      dplyr::bind_rows()
  })
  input <- dplyr::bind_rows(parts)

  resolved <- whep::resolve_admin_shares(input)

  # Exact row partition invariant: every input row lands in one output table.
  total_out <- nrow(resolved$shares) +
    nrow(resolved$dropped) +
    nrow(resolved$excluded)
  testthat::expect_equal(total_out, nrow(input))
  testthat::expect_equal(nrow(resolved$excluded), 0L)

  cov <- dplyr::arrange(resolved$coverage, .data$year)
  testthat::expect_identical(cov$year, 2001:2005)
  testthat::expect_identical(cov$resolved_indicator, ladder)

  # Every yield row is dropped as indicator_never_binds; other losers as
  # indicator_precedence.
  yield_drop <- dplyr::filter(resolved$dropped, .data$indicator_used == "yield")
  other_drop <- dplyr::filter(resolved$dropped, .data$indicator_used != "yield")
  testthat::expect_equal(nrow(yield_drop), 10L)
  testthat::expect_true(all(yield_drop$drop_reason == "indicator_never_binds"))
  testthat::expect_true(all(other_drop$drop_reason == "indicator_precedence"))

  # Indicator switches fire on every year 2002..2005.
  ind_sw <- dplyr::filter(
    resolved$seams,
    .data$seam_kind == "indicator_switch"
  ) |>
    dplyr::arrange(.data$seam_year)
  testthat::expect_identical(ind_sw$seam_year, 2002:2005)
  testthat::expect_identical(ind_sw$value_from, ladder[1:4])
  testthat::expect_identical(ind_sw$value_to, ladder[2:5])
})

testthat::test_that("resolution conserves sum-to-1 shares and is idempotent on winners", {
  input <- dplyr::bind_rows(
    .asr_polity_rows(
      polity_code = "ESP-1800-2025",
      year = 2005L,
      source = "pub_t1",
      tier = 1L,
      grain = "admin1",
      units = c("ES-A", "ES-B", "ES-C"),
      value = c(20, 30, 50),
      share = c(0.2, 0.3, 0.5)
    ),
    .asr_polity_rows(
      polity_code = "ESP-1800-2025",
      year = 2005L,
      source = "finer_shares_only",
      tier = 3L,
      grain = "admin2",
      units = c("ES-1", "ES-2", "ES-3", "ES-4"),
      value = rep(NA_real_, 4L),
      share = c(0.1, 0.25, 0.35, 0.3)
    ),
    .asr_polity_rows(
      polity_code = "FRA-1919-2025",
      year = 2005L,
      source = "pub_t1",
      tier = 1L,
      grain = "admin1",
      units = c("FR-1", "FR-2"),
      value = c(400, 600),
      share = c(0.4, 0.6)
    )
  )

  res1 <- whep::resolve_admin_shares(input)
  res2 <- whep::resolve_admin_shares(input)
  testthat::expect_identical(res1, res2)

  # Sum-to-1 share conservation per (polity_code, level, item_prod_code, year).
  sums <- res1$shares |>
    dplyr::summarise(
      share_sum = sum(.data$share),
      .by = c("polity_code", "level", "item_prod_code", "year")
    )
  testthat::expect_equal(sums$share_sum, rep(1, nrow(sums)), tolerance = 1e-12)

  # Re-resolving winning rows (without resolution metadata) preserves every
  # winning row, share sum, reporting-unit set, and seam.
  winners_raw <- dplyr::select(
    res1$shares,
    -"resolved_source",
    -"resolved_tier",
    -"resolved_grain",
    -"resolution_rule"
  )
  re_res <- whep::resolve_admin_shares(winners_raw)
  testthat::expect_equal(nrow(re_res$dropped), 0L)
  testthat::expect_equal(nrow(re_res$excluded), 0L)
  testthat::expect_identical(
    dplyr::select(
      re_res$shares,
      -"resolution_rule"
    ),
    dplyr::select(
      res1$shares,
      -"resolution_rule"
    )
  )
  testthat::expect_identical(
    dplyr::select(re_res$coverage, -"resolution_rule"),
    dplyr::select(res1$coverage, -"resolution_rule")
  )
  testthat::expect_identical(re_res$seams, res1$seams)
})

testthat::test_that("livestock head_count series resolve per species_group and guard item XOR", {
  lvst <- dplyr::bind_rows(
    .asr_polity_rows(
      year = 2010L,
      source = "pub_t1",
      tier = 1L,
      grain = "admin1",
      indicator = "head_count",
      item_prod_code = NA_integer_,
      species_group = "pigs"
    ),
    .asr_polity_rows(
      year = 2010L,
      source = "fine_t2",
      tier = 2L,
      grain = "admin2",
      indicator = "head_count",
      item_prod_code = NA_integer_,
      species_group = "pigs",
      units = c("P1", "P2", "P3"),
      value = c(10, 20, 70),
      share = c(0.1, 0.2, 0.7)
    ),
    .asr_polity_rows(
      year = 2010L,
      source = "pub_t1",
      tier = 1L,
      grain = "admin1",
      indicator = "head_count",
      item_prod_code = NA_integer_,
      species_group = "cattle_dairy"
    ),
    .asr_polity_rows(
      year = 2011L,
      source = "fine_t2",
      tier = 2L,
      grain = "admin2",
      indicator = "head_count",
      item_prod_code = NA_integer_,
      species_group = "pigs",
      units = c("P1", "P2"),
      value = c(40, 60),
      share = c(0.4, 0.6)
    )
  )

  res <- whep::resolve_admin_shares(lvst)
  testthat::expect_equal(nrow(res$shares) + nrow(res$dropped), nrow(lvst))

  pigs_cov <- dplyr::filter(res$coverage, .data$species_group == "pigs") |>
    dplyr::arrange(.data$year)
  cattle_cov <- dplyr::filter(
    res$coverage,
    .data$species_group == "cattle_dairy"
  )
  testthat::expect_identical(pigs_cov$resolved_source, c("fine_t2", "fine_t2"))
  testthat::expect_identical(pigs_cov$coverage_change, c(FALSE, TRUE))
  testthat::expect_identical(cattle_cov$resolved_source, "pub_t1")
  testthat::expect_identical(cattle_cov$coverage_change, FALSE)

  # Container-wide override (item_prod_code = NA) applies cleanly to livestock.
  ov <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_prod_code = NA_integer_,
    source = "pub_t1"
  )
  res_ov <- whep::resolve_admin_shares(lvst, overrides = ov)
  pigs_2010 <- dplyr::filter(
    res_ov$coverage,
    .data$species_group == "pigs",
    .data$year == 2010L
  )
  testthat::expect_identical(pigs_2010$resolved_source, "pub_t1")
  testthat::expect_identical(pigs_2010$resolution_rule, "override")

  # Rows carrying BOTH item_prod_code and species_group or NEITHER abort.
  both_bad <- .asr_polity_rows(item_prod_code = 15L, species_group = "pigs")
  neither_bad <- .asr_polity_rows(
    item_prod_code = NA_integer_,
    species_group = NA_character_
  )
  testthat::expect_error(
    whep::resolve_admin_shares(both_bad),
    class = "whep_error_admin_no_item"
  )
  testthat::expect_error(
    whep::resolve_admin_shares(neither_bad),
    class = "whep_error_admin_no_item"
  )
})

testthat::test_that("edge cases: single-row, all-excluded, all-yield, partial not_shipped, NA nuts_version seams, and 15-group split alignment", {
  # 1. Single-row input.
  one <- .asr_polity_rows(units = "U1", value = 50, share = 1)
  res_one <- whep::resolve_admin_shares(one)
  testthat::expect_equal(nrow(res_one$shares), 1L)
  testthat::expect_equal(nrow(res_one$coverage), 1L)
  testthat::expect_equal(nrow(res_one$seams), 1L)
  testthat::expect_identical(res_one$seams$seam_kind, "start")
  testthat::expect_identical(res_one$coverage$n_units_reporting, 1L)

  # 2. All rows excluded by constraint_exclude.
  res_ex <- whep::resolve_admin_shares(
    one,
    constraint_exclude = list("ESP-1800-2025" = 2010L)
  )
  testthat::expect_equal(
    vapply(res_ex, nrow, integer(1L)),
    c(shares = 0L, seams = 0L, coverage = 0L, excluded = 1L, dropped = 0L)
  )

  # 3. All rows are yield (indicator_never_binds).
  y_only <- .asr_polity_rows(indicator = "yield")
  res_y <- whep::resolve_admin_shares(y_only)
  testthat::expect_equal(nrow(res_y$shares), 0L)
  testthat::expect_equal(nrow(res_y$coverage), 0L)
  testthat::expect_equal(nrow(res_y$seams), 0L)
  testthat::expect_equal(nrow(res_y$dropped), 2L)
  testthat::expect_true(all(
    res_y$dropped$drop_reason == "indicator_never_binds"
  ))

  # 4. Partial not_shipped flags only the named source.
  two_pols <- dplyr::bind_rows(
    .asr_polity_rows(polity_code = "ESP-1800-2025", source = "shipped_src"),
    .asr_polity_rows(polity_code = "FRA-1919-2025", source = "private_src")
  )
  res_ns <- whep::resolve_admin_shares(two_pols, not_shipped = "private_src")
  cov_ns <- dplyr::arrange(res_ns$coverage, .data$polity_code)
  testthat::expect_identical(cov_ns$not_shipped, c(FALSE, TRUE))

  # 5. nuts_version NA -> value -> value -> NA -> NA seam symmetry.
  nuts_vals <- c(NA_character_, "2016", "2016", NA_character_, NA_character_)
  nuts_in <- purrr::map(seq_along(nuts_vals), function(i) {
    .asr_polity_rows(year = 2000L + i, nuts_version = nuts_vals[[i]])
  }) |>
    dplyr::bind_rows()
  nuts_seams <- whep::resolve_admin_shares(nuts_in)$seams |>
    dplyr::filter(.data$seam_kind == "nuts_version_switch") |>
    dplyr::arrange(.data$seam_year)
  testthat::expect_identical(nuts_seams$seam_year, c(2002L, 2004L))
  testthat::expect_identical(nuts_seams$value_from, c(NA_character_, "2016"))
  testthat::expect_identical(nuts_seams$value_to, c("2016", NA_character_))

  # 6. 15 groups (>= 10) align reporting_units to each exact year.
  yrs15 <- 2000:2014
  many <- purrr::map(yrs15, function(y) {
    .asr_polity_rows(year = y, units = paste0("Y", y, c("-A", "-B")))
  }) |>
    dplyr::bind_rows()
  cov15 <- whep::resolve_admin_shares(many)$coverage |>
    dplyr::arrange(.data$year)
  testthat::expect_equal(nrow(cov15), 15L)
  expected_ru <- paste0("Y", yrs15, "-A|Y", yrs15, "-B")
  testthat::expect_identical(cov15$reporting_units, expected_ru)
})

testthat::test_that("validation guards abort on non-finite, negative, duplicate-key, and bad native args", {
  base <- .asr_polity_rows()

  # Inf / -Inf value and NaN share abort with whep_error_admin_nonfinite.
  inf_val <- base
  inf_val$value[1L] <- Inf
  testthat::expect_error(
    whep::resolve_admin_shares(inf_val),
    class = "whep_error_admin_nonfinite"
  )
  nan_sh <- base
  nan_sh$share[1L] <- NaN
  testthat::expect_error(
    whep::resolve_admin_shares(nan_sh),
    class = "whep_error_admin_nonfinite"
  )

  # Negative value, share > 1, duplicate key, and extra column abort schema.
  neg_val <- base
  neg_val$value[1L] <- -1
  testthat::expect_error(
    whep::resolve_admin_shares(neg_val),
    class = "whep_error_schema_violation"
  )
  big_sh <- base
  big_sh$share[1L] <- 1.5
  testthat::expect_error(
    whep::resolve_admin_shares(big_sh),
    class = "whep_error_schema_violation"
  )
  dup_key <- dplyr::bind_rows(base, base[1L, ])
  testthat::expect_error(
    whep::resolve_admin_shares(dup_key),
    class = "whep_error_schema_violation"
  )
  extra_col <- dplyr::mutate(base, extra_junk = 1L)
  testthat::expect_error(
    whep::resolve_admin_shares(extra_col),
    class = "whep_error_schema_violation"
  )

  # Native polity_code constraint_exclude bad shapes and year values.
  testthat::expect_error(
    whep::resolve_admin_shares(base, constraint_exclude = list(2010L)),
    class = "whep_error_admin_exclude"
  )
  testthat::expect_error(
    whep::resolve_admin_shares(base, constraint_exclude = list(" " = 2010L)),
    class = "whep_error_admin_exclude"
  )
  testthat::expect_error(
    whep::resolve_admin_shares(
      base,
      constraint_exclude = list("ESP-1800-2025" = 2010.5)
    ),
    class = "whep_error_admin_exclude"
  )
  testthat::expect_error(
    whep::resolve_admin_shares(
      base,
      constraint_exclude = list("ESP-1800-2025" = NA_integer_)
    ),
    class = "whep_error_admin_exclude"
  )

  # Native polity_code overrides validation + exact duplicate row dedup.
  testthat::expect_error(
    whep::resolve_admin_shares(base, overrides = "bad"),
    class = "whep_error_admin_overrides"
  )
  testthat::expect_error(
    whep::resolve_admin_shares(
      base,
      overrides = tibble::tibble(
        polity_code = NA_character_,
        source = "S1"
      )
    ),
    class = "whep_error_admin_overrides"
  )
  testthat::expect_error(
    whep::resolve_admin_shares(
      base,
      overrides = tibble::tibble(
        polity_code = "ESP-1800-2025",
        source = NA_character_
      )
    ),
    class = "whep_error_admin_overrides"
  )
  # Identical duplicate override rows are deduplicated cleanly without error.
  dup_ov <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    source = c("S1", "S1")
  )
  res_dup_ov <- whep::resolve_admin_shares(base, overrides = dup_ov)
  testthat::expect_identical(
    unique(res_dup_ov$shares$resolution_rule),
    "override"
  )

  # Unmapped synthetic legacy area_code round-trips cleanly via AREA-99999.
  synth <- base |>
    dplyr::mutate(area_code = 99999L, .before = 1L) |>
    dplyr::select(-"polity_code")
  res_synth <- whep::resolve_admin_shares(synth)
  testthat::expect_identical(unique(res_synth$shares$area_code), 99999L)
  testthat::expect_identical(unique(res_synth$coverage$area_code), 99999L)
  testthat::expect_identical(unique(res_synth$seams$area_code), 99999L)
})

testthat::test_that("restricted provenance propagates from overrides and 0-row shares and data.table overrides stay clean", {
  mark_res <- function(df) {
    whep::whep_carry_access(dplyr::mutate(df, data_access = "restricted")) |>
      dplyr::select(-"data_access")
  }
  pub_shares <- dplyr::bind_rows(
    .asr_polity_rows(source = "S1", tier = 1L),
    .asr_polity_rows(source = "S2", tier = 2L)
  )
  res_ov <- mark_res(
    tibble::tibble(polity_code = "ESP-1800-2025", source = "S2")
  )
  out_ov <- whep::resolve_admin_shares(pub_shares, overrides = res_ov)
  for (nm in names(out_ov)) {
    testthat::expect_identical(
      whep::whep_data_access(out_ov[[nm]]),
      "restricted"
    )
    testthat::expect_null(attr(out_ov[[nm]], ".internal.selfref", exact = TRUE))
  }

  # Restricted 0-row shares propagates restricted provenance to all 5 tables.
  zero_res <- mark_res(.asr_polity_rows())[0L, , drop = FALSE]
  testthat::expect_identical(whep::whep_data_access(zero_res), "restricted")
  out_zero <- whep::resolve_admin_shares(zero_res)
  for (nm in names(out_zero)) {
    testthat::expect_equal(nrow(out_zero[[nm]]), 0L)
    testthat::expect_identical(
      whep::whep_data_access(out_zero[[nm]]),
      "restricted"
    )
  }

  # data.table overrides works cleanly and leaks no data.table class/selfref.
  dt_ov <- data.table::data.table(polity_code = "ESP-1800-2025", source = "S2")
  out_dt_ov <- whep::resolve_admin_shares(pub_shares, overrides = dt_ov)
  testthat::expect_identical(unique(out_dt_ov$shares$resolved_source), "S2")
  for (nm in names(out_dt_ov)) {
    testthat::expect_s3_class(out_dt_ov[[nm]], "tbl_df")
    testthat::expect_false(inherits(out_dt_ov[[nm]], "data.table"))
    testthat::expect_null(
      attr(out_dt_ov[[nm]], ".internal.selfref", exact = TRUE)
    )
  }
})

# --- Mechanical bug regressions (W672 bugs 1-6) ------------------------------

testthat::test_that("data.table shares leaks no .internal.selfref and preserves restricted access", {
  tbl <- dplyr::bind_rows(
    .asr_polity_rows(year = 2010L, source = "S1", tier = 1L),
    .asr_polity_rows(year = 2010L, source = "S2", tier = 2L),
    .asr_polity_rows(year = 2011L, source = "S1", tier = 1L)
  )
  ref <- whep::resolve_admin_shares(
    tbl,
    constraint_exclude = list("ESP-1800-2025" = 2011L)
  )
  dt_in <- data.table::as.data.table(tbl)
  res_dt <- whep::resolve_admin_shares(
    dt_in,
    constraint_exclude = list("ESP-1800-2025" = 2011L)
  )
  for (nm in names(res_dt)) {
    testthat::expect_s3_class(res_dt[[nm]], "tbl_df")
    testthat::expect_false(inherits(res_dt[[nm]], "data.table"))
    testthat::expect_null(
      attr(res_dt[[nm]], ".internal.selfref", exact = TRUE)
    )
    testthat::expect_identical(res_dt[[nm]], ref[[nm]])
  }

  # Restricted data.table shares keeps restricted provenance without selfref.
  dt_res <- data.table::as.data.table(tbl) |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()
  dt_res[, data_access := NULL]
  res_r <- whep::resolve_admin_shares(dt_res)
  for (nm in names(res_r)) {
    testthat::expect_null(attr(res_r[[nm]], ".internal.selfref", exact = TRUE))
    testthat::expect_identical(
      whep::whep_data_access(res_r[[nm]]),
      "restricted"
    )
  }
})

testthat::test_that("constraint_exclude rejects Inf, -Inf, out-of-int-range years and decimal area_code keys", {
  base_pol <- .asr_polity_rows()
  for (bad_yr in list(Inf, -Inf, 1e20, -1e20, 2147483648, -2147483648)) {
    testthat::expect_error(
      whep::resolve_admin_shares(
        base_pol,
        constraint_exclude = list("ESP-1800-2025" = bad_yr)
      ),
      class = "whep_error_admin_exclude"
    )
  }

  base_leg <- base_pol |>
    dplyr::mutate(area_code = 203L, .before = 1L) |>
    dplyr::select(-"polity_code")
  for (bad_yr in list(Inf, -Inf, 1e20)) {
    testthat::expect_error(
      whep::resolve_admin_shares(
        base_leg,
        constraint_exclude = list("203" = bad_yr)
      ),
      class = "whep_error_admin_exclude"
    )
  }
  for (bad_key in c("203.5", "203.0", "1e20", "203e-1")) {
    excl <- stats::setNames(list(2010L), bad_key)
    testthat::expect_error(
      whep::resolve_admin_shares(base_leg, constraint_exclude = excl),
      class = "whep_error_admin_exclude"
    )
  }
})

testthat::test_that("reporting_polity_code-only shares promotes cleanly to polity_code", {
  base_pol <- dplyr::bind_rows(
    .asr_polity_rows(year = 2010L, source = "S1", tier = 1L, grain = "admin1"),
    .asr_polity_rows(year = 2010L, source = "S2", tier = 2L, grain = "admin2")
  )
  rep_only <- dplyr::rename(base_pol, reporting_polity_code = "polity_code")
  ref <- whep::resolve_admin_shares(base_pol)
  res <- whep::resolve_admin_shares(rep_only)
  testthat::expect_identical(res, ref)

  # 0-row reporting_polity_code-only shares returns typed polity_code prototypes.
  res_zero <- whep::resolve_admin_shares(rep_only[0L, , drop = FALSE])
  testthat::expect_equal(
    vapply(res_zero, nrow, integer(1L)),
    c(shares = 0L, seams = 0L, coverage = 0L, excluded = 0L, dropped = 0L)
  )
  testthat::expect_true("polity_code" %in% names(res_zero$shares))
})

testthat::test_that("livestock coverage and seams order is canonical and invariant to input row order", {
  pigs <- .asr_polity_rows(
    year = 2010L,
    source = "S1",
    indicator = "head_count",
    item_prod_code = NA_integer_,
    species_group = "pigs"
  )
  cattle <- .asr_polity_rows(
    year = 2010L,
    source = "S1",
    indicator = "head_count",
    item_prod_code = NA_integer_,
    species_group = "cattle_dairy"
  )
  res_pc <- whep::resolve_admin_shares(dplyr::bind_rows(pigs, cattle))
  res_cp <- whep::resolve_admin_shares(dplyr::bind_rows(cattle, pigs))

  testthat::expect_identical(res_pc$coverage, res_cp$coverage)
  testthat::expect_identical(res_pc$seams, res_cp$seams)
  testthat::expect_identical(
    res_pc$coverage$species_group,
    c("cattle_dairy", "pigs")
  )
  testthat::expect_identical(
    res_pc$seams$species_group,
    c("cattle_dairy", "pigs")
  )
})

testthat::test_that("native polity_code shares aborts loudly on legacy area_code overrides", {
  pol_shares <- dplyr::bind_rows(
    .asr_polity_rows(source = "S1", tier = 1L),
    .asr_polity_rows(source = "S2", tier = 2L)
  )
  leg_ov <- tibble::tibble(area_code = 203L, source = "S2")
  testthat::expect_error(
    whep::resolve_admin_shares(pol_shares, overrides = leg_ov),
    class = "whep_error_admin_overrides"
  )
})
