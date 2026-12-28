# The default protein floor (62.1) and ceiling (85.05) g/cap/day from
# whep::nourishment_thresholds, restated as the exact 46 * 1.35 / 63 * 1.35
# doubles the packaged dataset stores so the boundary rows compare bit-exactly
# (the literals 62.1 / 85.05 are different doubles and would miss the boundary).
.protein_floor <- 46 * 1.35
.protein_ceiling <- 63 * 1.35

# A small supply spanning every class: below the floor, inside the adequate
# band, above the ceiling, and exactly on each boundary.
.nourish_fixture <- function() {
  tibble::tribble(
    ~polity_code,    ~protein_g_cap_day,
    "AUS-1901-2025", 30,
    "BWA-1966-2025", 70,
    "ESP-1800-2025", 100,
    "CHL-1902-2025", .protein_floor,
    "FRA-1919-2025", .protein_ceiling
  )
}

testthat::test_that("below-floor supply normalizes below 1 and is Under", {
  out <- whep::normalize_nourishment(.nourish_fixture())
  a10 <- dplyr::filter(out, .data$polity_code == "AUS-1901-2025")
  testthat::expect_equal(a10$value_norm, 30 / .protein_floor)
  testthat::expect_lt(a10$value_norm, 1)
  testthat::expect_equal(a10$nourish, "Under")
})

testthat::test_that("in-band supply normalizes to 1-2 and is Adequate", {
  out <- whep::normalize_nourishment(.nourish_fixture())
  a20 <- dplyr::filter(out, .data$polity_code == "BWA-1966-2025")
  expected <- 1 + (70 - .protein_floor) / (.protein_ceiling - .protein_floor)
  testthat::expect_equal(a20$value_norm, expected)
  testthat::expect_gt(a20$value_norm, 1)
  testthat::expect_lt(a20$value_norm, 2)
  testthat::expect_equal(a20$nourish, "Adequate")
})

testthat::test_that("above-ceiling supply normalizes above 2 and is Over", {
  out <- whep::normalize_nourishment(.nourish_fixture())
  a30 <- dplyr::filter(out, .data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(a30$value_norm, 1 + 100 / .protein_ceiling)
  testthat::expect_gt(a30$value_norm, 2)
  testthat::expect_equal(a30$nourish, "Over")
})

testthat::test_that("the exact floor scores 1 (Adequate) and ceiling 2 (Over)", {
  out <- whep::normalize_nourishment(.nourish_fixture())
  a40 <- dplyr::filter(out, .data$polity_code == "CHL-1902-2025")
  a50 <- dplyr::filter(out, .data$polity_code == "FRA-1919-2025")
  testthat::expect_equal(a40$value_norm, 1)
  testthat::expect_equal(a40$nourish, "Adequate")
  testthat::expect_equal(a50$value_norm, 2)
  testthat::expect_equal(a50$nourish, "Over")
})

testthat::test_that("normalize_nourishment defaults to the protein bounds", {
  # With no thresholds supplied, the packaged protein floor/ceiling are used.
  out <- whep::normalize_nourishment(
    tibble::tibble(protein_g_cap_day = c(50, .protein_ceiling))
  )
  testthat::expect_equal(out$value_norm, c(50 / .protein_floor, 2))
  testthat::expect_equal(out$nourish, c("Under", "Over"))
})

testthat::test_that("value_col and thresholds switch to the energy axis", {
  x <- tibble::tibble(energy_kcal_cap_day = c(2000, 2600, 3000))
  out <- whep::normalize_nourishment(
    x,
    value_col = energy_kcal_cap_day,
    thresholds = c(floor = 2300, ceiling = 2900)
  )
  testthat::expect_equal(
    out$value_norm,
    c(2000 / 2300, 1 + (2600 - 2300) / (2900 - 2300), 1 + 3000 / 2900)
  )
  testthat::expect_equal(out$nourish, c("Under", "Adequate", "Over"))
})

testthat::test_that("normalize_nourishment aborts on malformed thresholds", {
  testthat::expect_error(
    whep::normalize_nourishment(
      tibble::tibble(protein_g_cap_day = 60),
      thresholds = c(low = 62.1, high = 85.05)
    ),
    "floor|ceiling"
  )
})

testthat::test_that("missing nourishment remains unclassified", {
  out <- whep::normalize_nourishment(
    tibble::tibble(protein_g_cap_day = NA_real_)
  )
  testthat::expect_true(is.na(out$value_norm))
  testthat::expect_true(is.na(out$nourish))
})

# ---- per-country-year bands (#500) -----------------------------------------

testthat::test_that("a data-frame threshold classifies row by row", {
  # The whole point of the composed band: two countries with the SAME supply
  # can land on different sides, because their demography, inequality, loss and
  # diet quality differ. A flat pair cannot express that.
  supply <- tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day,
    2010L, "AUS-1901-2025", 70,
    2010L, "BWA-1966-2025", 70
  )
  band <- tibble::tribble(
    ~year, ~polity_code,    ~floor_g_cap_day, ~ceiling_g_cap_day,
    2010L, "AUS-1901-2025", 60,               90,
    2010L, "BWA-1966-2025", 75,               95
  )
  out <- whep::normalize_nourishment(supply, thresholds = band)
  testthat::expect_equal(out$nourish, c("Adequate", "Under"))
  # The joined bound columns must not leak into the output.
  testthat::expect_false(any(startsWith(names(out), ".nourish")))
})

testthat::test_that("the short floor/ceiling names work too", {
  supply <- tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day,
    2010L, "AUS-1901-2025", 70
  )
  band <- tibble::tribble(
    ~year, ~polity_code,    ~floor, ~ceiling,
    2010L, "AUS-1901-2025", 60,     90
  )
  out <- whep::normalize_nourishment(supply, thresholds = band)
  testthat::expect_equal(out$nourish, "Adequate")
})

testthat::test_that("a row with no band is NA, not silently flat", {
  # Falling back to the retired flat pair would mix two threshold vintages
  # inside one classification without saying so.
  supply <- tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day,
    2010L, "AUS-1901-2025", 70,
    2010L, "ISL-1800-2025", 70
  )
  band <- tibble::tribble(
    ~year, ~polity_code,    ~floor_g_cap_day, ~ceiling_g_cap_day,
    2010L, "AUS-1901-2025", 60,               90
  )
  testthat::expect_warning(
    whep::normalize_nourishment(supply, thresholds = band),
    "no threshold band"
  )
  out <- suppressWarnings(
    whep::normalize_nourishment(supply, thresholds = band)
  )
  testthat::expect_equal(out$nourish, c("Adequate", NA_character_))
})

testthat::test_that("a data frame without bound columns aborts", {
  supply <- tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day,
    2010L, "AUS-1901-2025", 70
  )
  testthat::expect_error(
    whep::normalize_nourishment(
      supply,
      thresholds = tibble::tribble(~year, ~polity_code, 2010L, "AUS-1901-2025")
    ),
    "floor"
  )
})

testthat::test_that("a band with a duplicated country-year aborts", {
  # Found by review: this seam takes ANY data frame, and two rows for one
  # country-year silently duplicated the country -- one output row per
  # candidate band, each with a different class. Every headcount downstream
  # would then count it twice. build_nourishment_band() cannot produce that,
  # but a hand-built or joined-up band can.
  supply <- tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day,
    2010L, "AUS-1901-2025", 70
  )
  band <- tibble::tribble(
    ~year, ~polity_code,    ~floor_g_cap_day, ~ceiling_g_cap_day,
    2010L, "AUS-1901-2025", 60,               90,
    2010L, "AUS-1901-2025", 65,               95
  )
  testthat::expect_error(
    whep::normalize_nourishment(supply, thresholds = band),
    "one row per"
  )
})

testthat::test_that("a band with a missing ceiling is reported, not silent", {
  # The warning used to test the floor only, so a row whose ceiling was NA
  # scored NA and vanished from the classification without a word.
  supply <- tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day,
    2010L, "AUS-1901-2025", 70
  )
  band <- tibble::tribble(
    ~year, ~polity_code,    ~floor_g_cap_day, ~ceiling_g_cap_day,
    2010L, "AUS-1901-2025", 60,               NA_real_
  )
  testthat::expect_warning(
    whep::normalize_nourishment(supply, thresholds = band),
    "no threshold band"
  )
  out <- suppressWarnings(
    whep::normalize_nourishment(supply, thresholds = band)
  )
  testthat::expect_true(is.na(out$nourish))
})

testthat::test_that("two unbanded polities are named, not a cli crash", {
  # Interpolating a vector as cli's pluralisation quantity is only allowed at
  # length 1. One unbanded polity warned; two or more aborted from inside the
  # warning with "length(object) == 1 is not TRUE", so the guard against a
  # silent classification gap took down the classification instead.
  supply <- tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day,
    2010L, "AUS-1901-2025", 70,
    2010L, "BWA-1966-2025", 70,
    2010L, "ESP-1800-2025", 70
  )
  band <- tibble::tribble(
    ~year, ~polity_code,    ~floor_g_cap_day, ~ceiling_g_cap_day,
    2010L, "AUS-1901-2025", 60,               90
  )
  testthat::expect_warning(
    out <- whep::normalize_nourishment(supply, thresholds = band),
    "Polity codes: BWA-1966-2025 and ESP-1800-2025"
  )
  testthat::expect_equal(sum(is.na(out$nourish)), 2L)
})

# ---- Policy 11: pure polity_code operation and parity (#1674) --------------

testthat::test_that("normalize_nourishment runs natively on pure polity_code with parity", {
  supply_leg <- tibble::tribble(
    ~year, ~area_code, ~protein_g_cap_day,
    2010L, 10L,        70,
    2010L, 20L,        70
  )
  band_leg <- tibble::tribble(
    ~year, ~area_code, ~floor_g_cap_day, ~ceiling_g_cap_day,
    2010L, 10L,        60,               90,
    2010L, 20L,        75,               95
  )
  supply_pol <- tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day,
    2010L, "AUS-1901-2025", 70,
    2010L, "BWA-1966-2025", 70
  )
  band_pol <- tibble::tribble(
    ~year, ~polity_code,    ~floor_g_cap_day, ~ceiling_g_cap_day,
    2010L, "AUS-1901-2025", 60,               90,
    2010L, "BWA-1966-2025", 75,               95
  )

  out_leg <- whep::normalize_nourishment(supply_leg, thresholds = band_leg)
  out_pol <- whep::normalize_nourishment(supply_pol, thresholds = band_pol)

  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_identical(out_pol$polity_code, supply_pol$polity_code)
  testthat::expect_identical(out_pol$value_norm, out_leg$value_norm)
  testthat::expect_identical(out_pol$nourish, out_leg$nourish)

  # Mixed polity_code supply + legacy area_code band (and vice versa).
  out_mix1 <- whep::normalize_nourishment(supply_pol, thresholds = band_leg)
  out_mix2 <- whep::normalize_nourishment(supply_leg, thresholds = band_pol)
  testthat::expect_identical(out_mix1$value_norm, out_leg$value_norm)
  testthat::expect_identical(out_mix2$value_norm, out_leg$value_norm)

  # reporting_polity_code-only tables also work without area_code.
  out_rpc <- whep::normalize_nourishment(
    dplyr::rename(supply_pol, reporting_polity_code = "polity_code"),
    thresholds = dplyr::rename(band_pol, reporting_polity_code = "polity_code")
  )
  testthat::expect_false("area_code" %in% names(out_rpc))
  testthat::expect_false("polity_code" %in% names(out_rpc))
  testthat::expect_identical(out_rpc$value_norm, out_leg$value_norm)
})

testthat::test_that("pure polity_code unbanded warning and duplicate guard fire cleanly", {
  supply_pol <- tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day,
    2010L, "AUS-1901-2025", 70,
    2010L, "BWA-1966-2025", 70,
    2010L, "ESP-1800-2025", 70
  )
  band_pol <- tibble::tribble(
    ~year, ~polity_code,    ~floor, ~ceiling,
    2010L, "AUS-1901-2025", 60,     90
  )
  testthat::expect_warning(
    out <- whep::normalize_nourishment(supply_pol, thresholds = band_pol),
    "Polity codes: BWA-1966-2025 and ESP-1800-2025"
  )
  testthat::expect_equal(
    out$nourish,
    c("Adequate", NA_character_, NA_character_)
  )

  dup_band <- dplyr::bind_rows(band_pol, band_pol)
  testthat::expect_error(
    whep::normalize_nourishment(supply_pol[1, ], thresholds = dup_band),
    "one row per"
  )
})

testthat::test_that("normalize_nourishment handles empty, NA bounds, data.table, and restricted", {
  empty_x <- tibble::tibble(
    year = integer(0L),
    polity_code = character(0L),
    protein_g_cap_day = numeric(0L)
  )
  band_pol <- tibble::tribble(
    ~year, ~polity_code,    ~floor, ~ceiling,
    2010L, "AUS-1901-2025", 60,     90
  )
  out_e1 <- whep::normalize_nourishment(empty_x)
  out_e2 <- whep::normalize_nourishment(empty_x, thresholds = band_pol)
  testthat::expect_identical(nrow(out_e1), 0L)
  testthat::expect_identical(nrow(out_e2), 0L)

  # Partial NA bounds: below floor still scores value/floor; above ceiling
  # still scores 1 + value/ceiling.
  part_x <- tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day,
    2010L, "AUS-1901-2025", 50,
    2010L, "BWA-1966-2025", 100
  )
  part_b <- tibble::tribble(
    ~year, ~polity_code,    ~floor,   ~ceiling,
    2010L, "AUS-1901-2025", 60,       NA_real_,
    2010L, "BWA-1966-2025", NA_real_, 85
  )
  out_part <- suppressWarnings(
    whep::normalize_nourishment(part_x, thresholds = part_b)
  )
  testthat::expect_equal(out_part$value_norm, c(50 / 60, 1 + 100 / 85))
  testthat::expect_identical(out_part$nourish, c("Under", "Over"))

  # Caller data.table immutability on flat and data-frame thresholds.
  dt_x <- data.table::data.table(
    year = c(2010L, 2010L),
    polity_code = c("AUS-1901-2025", "BWA-1966-2025"),
    protein_g_cap_day = c(70, 30)
  )
  dt_b <- data.table::data.table(
    year = c(2010L, 2010L),
    polity_code = c("AUS-1901-2025", "BWA-1966-2025"),
    floor = c(60, 60),
    ceiling = c(90, 90)
  )
  dt_x_snap <- data.table::copy(dt_x)
  dt_b_snap <- data.table::copy(dt_b)
  out_flat <- whep::normalize_nourishment(dt_x)
  out_df <- whep::normalize_nourishment(dt_x, thresholds = dt_b)
  testthat::expect_identical(dt_x, dt_x_snap)
  testthat::expect_identical(dt_b, dt_b_snap)
  testthat::expect_identical(out_df$nourish, c("Adequate", "Under"))
  testthat::expect_identical(nrow(out_flat), 2L)

  # Restricted provenance propagates from either x or thresholds.
  restr_b <- whep::whep_carry_access(
    band_pol,
    tibble::tibble(data_access = "restricted")
  )
  out_rb <- whep::normalize_nourishment(
    tibble::tibble(
      year = 2010L,
      polity_code = "AUS-1901-2025",
      protein_g_cap_day = 70
    ),
    thresholds = restr_b
  )
  testthat::expect_identical(whep::whep_data_access(out_rb), "restricted")

  # Boundary exit preserves dplyr many-to-one error class on duplicate maps.
  dup_b <- list(
    legacy = TRUE,
    map = tibble::tribble(
      ~year, ~polity_code,    ~area_code,
      2010L, "AUS-1901-2025", 10L,
      2010L, "AUS-1901-2025", 11L
    )
  )
  testthat::expect_error(
    whep:::.nourish_boundary_exit(
      tibble::tibble(year = 2010L, polity_code = "AUS-1901-2025", v = 1),
      dup_b
    ),
    class = "dplyr_error_join_relationship_many_to_one"
  )
})

testthat::test_that(".nourish_match_bounds never matches NA polity_code or NA year across rows", {
  # Distinct unresolved area_codes both resolve to polity_code = NA in 2010;
  # area 99999 must NOT inherit area 88888's threshold via NA == NA matching.
  x_n <- tibble::tibble(
    year = c(2010L, 2010L),
    area_code = c(203L, 99999L),
    kcal_cap_day = c(2500, 2500)
  )
  th_n <- tibble::tibble(
    year = c(2010L, 2010L),
    area_code = c(203L, 88888L),
    floor = c(2000, 1800),
    ceiling = c(2600, 2200)
  )
  testthat::expect_warning(
    out <- whep::normalize_nourishment(x_n, kcal_cap_day, thresholds = th_n),
    "no threshold band"
  )
  testthat::expect_identical(out$nourish[1L], "Adequate")
  testthat::expect_true(is.na(out$value_norm[2L]))
  testthat::expect_true(is.na(out$nourish[2L]))

  # Large-grid branch (n_grid > 5e6) must also never match NA polity_code or
  # NA year via paste("NA", ...).
  n_big <- 2500L
  th_big <- tibble::tibble(
    year = c(seq_len(n_big), 2010L, NA_integer_),
    polity_code = c(
      sprintf("POL-%04d", seq_len(n_big)),
      NA_character_,
      "ESP-1800-2025"
    ),
    floor = rep(2000, n_big + 2L),
    ceiling = rep(2600, n_big + 2L)
  )
  x_big <- tibble::tibble(
    year = c(1L, 2010L, NA_integer_),
    polity_code = c("POL-0001", NA_character_, "ESP-1800-2025"),
    kcal_cap_day = c(2500, 2500, 2500)
  )
  testthat::expect_warning(
    out_big <- whep::normalize_nourishment(
      x_big,
      kcal_cap_day,
      thresholds = th_big
    ),
    "no threshold band"
  )
  testthat::expect_identical(out_big$nourish[1L], "Adequate")
  testthat::expect_true(all(is.na(out_big$value_norm[2:3])))
  testthat::expect_true(all(is.na(out_big$nourish[2:3])))
})
