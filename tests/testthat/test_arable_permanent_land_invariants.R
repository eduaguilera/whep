# Offline land-accounting conservation, homogeneity, regime-bound, provenance,
# and edge-case invariant tests for R/arable_permanent_land.R.

# Shared offline fixtures and helpers -----------------------------------------

.apli_items <- function() {
  tibble::tribble(
    ~item_cbs_code, ~Herb_Woody,
    2000L,          "Herbaceous",
    2001L,          "Herbaceous",
    2002L,          "Herbaceous",
    2003L,          "Herbaceous",
    2511L,          "Herbaceous",
    2513L,          "Herbaceous",
    2514L,          "Herbaceous",
    2560L,          "Woody",
    2611L,          "Woody"
  )
}

.apli_empty_tg <- function() {
  tibble::tibble(
    polity_code = character(),
    year = integer(),
    item_cbs_code = integer(),
    impact_u = numeric()
  )
}

.apli_rl_panel <- function(scale = 1) {
  tibble::tribble(
    ~polity_code,    ~item_code, ~element, ~unit,     ~year, ~value,
    "ESP-1800-2025", 6620L,      "Area",   "1000 ha", 2010L, 1000 * scale,
    "ESP-1800-2025", 6621L,      "Area",   "1000 ha", 2010L, 700 * scale,
    "ESP-1800-2025", 6650L,      "Area",   "1000 ha", 2010L, 300 * scale,
    "FRA-1919-2025", 6620L,      "Area",   "1000 ha", 2010L, 2000 * scale,
    "FRA-1919-2025", 6621L,      "Area",   "1000 ha", 2010L, 1800 * scale,
    "TUN-1881-2025", 6620L,      "Area",   "1000 ha", 2010L, 500 * scale,
    "TUN-1881-2025", 6650L,      "Area",   "1000 ha", 2010L, 210 * scale
  )
}

.apli_oecd_fao <- function() {
  yrs <- 1961L:1966L
  pols <- c(
    "ESP-1800-2025",
    "FRA-1919-2025",
    "ITA-1947-2025",
    "PRT-1800-2025"
  )
  bases <- c(10000, 18000, 12000, 3000)
  pfracs <- c(0.25, 0.10, 0.20, 0.30)
  rows <- purrr::map(seq_along(pols), function(i) {
    crop <- bases[[i]] * (1 + 0.015 * (yrs - 1961L))
    perm <- crop * pfracs[[i]]
    arab <- crop - perm
    tibble::tibble(
      polity_code = rep(pols[[i]], each = 3L, times = length(yrs)),
      item_code = rep(c(6620L, 6621L, 6650L), times = length(yrs)),
      element = "Area",
      unit = "1000 ha",
      year = rep(yrs, each = 3L),
      value = as.numeric(rbind(crop, arab, perm))
    )
  })
  dplyr::bind_rows(rows)
}

.apli_oecd_luh2 <- function(luh2_scale = 1) {
  yrs <- 1955L:1966L
  pols <- c(
    "ESP-1800-2025",
    "FRA-1919-2025",
    "ITA-1947-2025",
    "PRT-1800-2025"
  )
  bases <- c(10, 18, 12, 3) * luh2_scale
  pfracs <- c(0.25, 0.10, 0.20, 0.30)
  rows <- purrr::map(seq_along(pols), function(i) {
    tot <- bases[[i]] * (1 + 0.015 * (yrs - 1961L))
    pf <- pmin(pmax(pfracs[[i]] + 0.005 * (yrs - 1961L), 0.05), 0.90)
    per <- tot * pf
    ann <- tot - per
    tibble::tibble(
      polity_code = rep(pols[[i]], each = 2L, times = length(yrs)),
      year = rep(yrs, each = 2L),
      Land_Use = rep(c("c3ann", "c3per"), times = length(yrs)),
      Area_Mha = as.numeric(rbind(ann, per))
    )
  })
  dplyr::bind_rows(rows)
}

.apli_assert_land_identity <- function(tbl, tol = 1e-8) {
  testthat::expect_true(all(is.finite(tbl$arable_ha)))
  testthat::expect_true(all(is.finite(tbl$permanent_ha)))
  testthat::expect_true(all(is.finite(tbl$cropland_ha)))
  testthat::expect_true(all(tbl$arable_ha >= 0))
  testthat::expect_true(all(tbl$permanent_ha >= 0))
  testthat::expect_true(all(tbl$cropland_ha > 0))
  testthat::expect_equal(
    tbl$arable_ha + tbl$permanent_ha,
    tbl$cropland_ha,
    tolerance = tol
  )
  share <- tbl$permanent_ha / tbl$cropland_ha
  testthat::expect_true(all(share >= 0 & share <= 1))
}

# 1. FAO RL accounting identities, homogeneity, and ingest contracts ----------

testthat::test_that("FAO RL enforces identity and clamping across regimes", {
  # Covers: exact agreement, discrepant permanent, arable-only, permanent-only,
  # permanent overshoot (> cropland), arable overshoot (> cropland), explicit
  # zero arable, zero cropland (dropped), missing cropland (dropped), cropland
  # only (dropped), plus ignored non-target items/elements.
  rl_cases <- tibble::tribble(
    ~polity_code,    ~item_code, ~element,             ~unit,     ~year, ~value,
    "ESP-1800-2025", 6620L,      "Area",               "1000 ha", 2010L, 1000,
    "ESP-1800-2025", 6621L,      "Area",               "1000 ha", 2010L, 700,
    "ESP-1800-2025", 6650L,      "Area",               "1000 ha", 2010L, 300,
    "ESP-1800-2025", 6610L,      "Area",               "1000 ha", 2010L, 2500,
    "ESP-1800-2025", 6655L,      "Area",               "1000 ha", 2010L, 1500,
    "ESP-1800-2025", 6620L,      "Share in Land area", "%",       2010L, 35,
    "FRA-1919-2025", 6620L,      "Area",               "1000 ha", 2010L, 1000,
    "FRA-1919-2025", 6621L,      "Area",               "1000 ha", 2010L, 800,
    "FRA-1919-2025", 6650L,      "Area",               "1000 ha", 2010L, 250,
    "ITA-1947-2025", 6620L,      "Area",               "1000 ha", 2010L, 600,
    "ITA-1947-2025", 6621L,      "Area",               "1000 ha", 2010L, 450,
    "PRT-1800-2025", 6620L,      "Area",               "1000 ha", 2010L, 400,
    "PRT-1800-2025", 6650L,      "Area",               "1000 ha", 2010L, 150,
    "MHL-1874-2025", 6620L,      "Area",               "1000 ha", 2010L, 100,
    "MHL-1874-2025", 6650L,      "Area",               "1000 ha", 2010L, 130,
    "TUN-1881-2025", 6620L,      "Area",               "1000 ha", 2010L, 500,
    "TUN-1881-2025", 6621L,      "Area",               "1000 ha", 2010L, 520,
    "AUS-1901-2025", 6620L,      "Area",               "1000 ha", 2010L, 300,
    "AUS-1901-2025", 6621L,      "Area",               "1000 ha", 2010L, 0,
    "DEU-1990-2025", 6620L,      "Area",               "1000 ha", 2010L, 0,
    "DEU-1990-2025", 6621L,      "Area",               "1000 ha", 2010L, 0,
    "CHN-1950-2025", 6621L,      "Area",               "1000 ha", 2010L, 900,
    "CHN-1950-2025", 6650L,      "Area",               "1000 ha", 2010L, 100,
    "BWA-1966-2025", 6620L,      "Area",               "1000 ha", 2010L, 250
  )

  out <- whep::get_arable_permanent_land(years = 2010L, data = rl_cases)

  # Zero cropland (DEU), missing cropland (CHN), and cropland-only (BWA) drop.
  testthat::expect_setequal(
    out$polity_code,
    c(
      "AUS-1901-2025",
      "ESP-1800-2025",
      "FRA-1919-2025",
      "ITA-1947-2025",
      "MHL-1874-2025",
      "PRT-1800-2025",
      "TUN-1881-2025"
    )
  )
  # Non-negativity holds universally, even under source overshoots.
  testthat::expect_true(all(out$arable_ha >= 0 & out$permanent_ha >= 0))
  testthat::expect_true(all(out$cropland_ha > 0))

  # Discrepant permanent (FRA: 800 + 250 != 1000) sets permanent = 1000 - 800.
  fra <- out[out$polity_code == "FRA-1919-2025", ]
  testthat::expect_equal(fra$permanent_ha, 2e5)
  testthat::expect_equal(fra$arable_ha + fra$permanent_ha, fra$cropland_ha)

  # Arable-only (ITA) and permanent-only (PRT) reconstruct exact identity.
  ita <- out[out$polity_code == "ITA-1947-2025", ]
  testthat::expect_equal(ita$permanent_ha, 1.5e5)
  prt <- out[out$polity_code == "PRT-1800-2025", ]
  testthat::expect_equal(prt$arable_ha, 2.5e5)
  testthat::expect_equal(prt$permanent_ha, 1.5e5)

  # Permanent overshoot (MHL: permanent 130 > cropland 100) clamps arable at 0.
  mhl <- out[out$polity_code == "MHL-1874-2025", ]
  testthat::expect_equal(mhl$arable_ha, 0)
  testthat::expect_equal(mhl$permanent_ha, 1e5)
  testthat::expect_equal(mhl$arable_ha + mhl$permanent_ha, mhl$cropland_ha)

  # Arable overshoot (TUN: arable 520 > cropland 500) clamps permanent at 0.
  tun <- out[out$polity_code == "TUN-1881-2025", ]
  testthat::expect_equal(tun$arable_ha, 5.2e5)
  testthat::expect_equal(tun$permanent_ha, 0)
  testthat::expect_equal(tun$cropland_ha, 5e5)

  # Explicit zero arable (AUS) stays kept with all cropland as permanent.
  aus <- out[out$polity_code == "AUS-1901-2025", ]
  testthat::expect_equal(aus$arable_ha, 0)
  testthat::expect_equal(aus$permanent_ha, 3e5)

  # Exact identity holds for every non-overshoot polity.
  norm <- out[out$polity_code != "TUN-1881-2025", ]
  .apli_assert_land_identity(norm)
})

testthat::test_that("get_arable_permanent_land is homogeneous and stable", {
  base_out <- whep::get_arable_permanent_land(
    years = 2010L,
    data = .apli_rl_panel(scale = 1)
  )
  .apli_assert_land_identity(base_out)

  for (k in c(0.25, 2.5, 10)) {
    scaled <- whep::get_arable_permanent_land(
      years = 2010L,
      data = .apli_rl_panel(scale = k)
    )
    testthat::expect_identical(scaled$polity_code, base_out$polity_code)
    testthat::expect_equal(
      scaled$arable_ha,
      base_out$arable_ha * k,
      tolerance = 1e-10
    )
    testthat::expect_equal(
      scaled$permanent_ha,
      base_out$permanent_ha * k,
      tolerance = 1e-10
    )
    testthat::expect_equal(
      scaled$cropland_ha,
      base_out$cropland_ha * k,
      tolerance = 1e-10
    )
    testthat::expect_equal(
      scaled$permanent_ha / scaled$cropland_ha,
      base_out$permanent_ha / base_out$cropland_ha,
      tolerance = 1e-12
    )
  }

  # Permuting FAO and LUH2 row order yields bitwise identical output.
  fao_oecd <- .apli_oecd_fao()
  luh2_oecd <- .apli_oecd_luh2()
  ref <- whep::get_arable_permanent_land(
    years = 1955L:1966L,
    data = fao_oecd,
    luh2_data = luh2_oecd
  )
  perm_f <- rev(seq_len(nrow(fao_oecd)))
  perm_l <- rev(seq_len(nrow(luh2_oecd)))
  shuf <- whep::get_arable_permanent_land(
    years = 1955L:1966L,
    data = fao_oecd[perm_f, ],
    luh2_data = luh2_oecd[perm_l, ]
  )
  testthat::expect_identical(shuf, ref)
})

testthat::test_that("FAO RL conserves splits and skips LUH2 post-1961", {
  # Ethiopia PDR (62) in 1992 splits into Ethiopia (238) + Eritrea (178), 1993;
  # China aggregate (351) is dropped while mainland China (41) is retained;
  # NA values / NA years / NA area codes do not pollute valid rows.
  rl_split <- tibble::tribble(
    ~"Area Code", ~"Item Code", ~Element, ~Unit,     ~Year, ~Value,
    62L,          6620L,        "Area",   "1000 ha", 1992L, 12000,
    62L,          6621L,        "Area",   "1000 ha", 1992L, 11000,
    238L,         6620L,        "Area",   "1000 ha", 1993L, 11400,
    238L,         6621L,        "Area",   "1000 ha", 1993L, 10450,
    178L,         6620L,        "Area",   "1000 ha", 1993L, 600,
    178L,         6621L,        "Area",   "1000 ha", 1993L, 550,
    351L,         6620L,        "Area",   "1000 ha", 1993L, 130000,
    351L,         6621L,        "Area",   "1000 ha", 1993L, 120000,
    41L,          6620L,        "Area",   "1000 ha", 1993L, 125000,
    41L,          6621L,        "Area",   "1000 ha", 1993L, 115000,
    41L,          6620L,        "Area",   "1000 ha", 1993L, NA_real_,
    41L,          6620L,        "Area",   "1000 ha", NA_integer_, 999,
    NA_integer_,  6620L,        "Area",   "1000 ha", 1993L, 999
  )

  # Poison .read_input() to prove years >= 1961 never reads luh2-areas.
  out <- testthat::with_mocked_bindings(
    whep::get_arable_permanent_land(years = c(1992L, 1993L), data = rl_split),
    .read_input = function(...) {
      cli::cli_abort("Unexpected pin read on post-1961 request.")
    },
    .package = "whep"
  )

  testthat::expect_setequal(
    out$polity_code,
    c("CHN-1950-2025", "ERI-1993-2025", "ETH-1952-1993", "ETH-1993-2025")
  )
  .apli_assert_land_identity(out)

  # Exact area conservation across the Ethiopia/Eritrea 1992 -> 1993 split.
  eth92 <- out[out$year == 1992L, ]
  horn93 <- out[
    out$year == 1993L &
      out$polity_code %in% c("ETH-1993-2025", "ERI-1993-2025"),
  ]
  testthat::expect_equal(sum(horn93$cropland_ha), sum(eth92$cropland_ha))
  testthat::expect_equal(sum(horn93$arable_ha), sum(eth92$arable_ha))
  testthat::expect_equal(sum(horn93$permanent_ha), sum(eth92$permanent_ha))

  # China mainland survived without double-counting China 351 or NA pollution.
  chn <- out[out$polity_code == "CHN-1950-2025", ]
  testthat::expect_identical(nrow(chn), 1L)
  testthat::expect_equal(chn$cropland_ha, 1.25e8)
  testthat::expect_equal(chn$arable_ha, 1.15e8)
  testthat::expect_equal(chn$permanent_ha, 1.0e7)
})

testthat::test_that("RL unit-key, resolver, schema, and empty contracts hold", {
  # .rl_unit_key(): empty, scalar, NA, whitespace/tabs, and duplicate fast path.
  testthat::expect_identical(whep:::.rl_unit_key(character(0)), character(0))
  testthat::expect_identical(whep:::.rl_unit_key(NA_character_), NA_character_)
  testthat::expect_identical(whep:::.rl_unit_key(" 1000\tHa "), "1000ha")
  u_in <- c("1000 ha", "1000HA", "1000  Ha", NA_character_, "1000 ha")
  testthat::expect_identical(
    whep:::.rl_unit_key(u_in),
    c("1000ha", "1000ha", "1000ha", NA_character_, "1000ha")
  )

  # .apl_resolve_fao_polity(): empty, unique fast path vs duplicate dedup path.
  testthat::expect_identical(
    whep:::.apl_resolve_fao_polity(integer(0), integer(0)),
    character(0)
  )
  u_areas <- c(10L, 203L, 351L, NA_integer_)
  u_years <- c(2010L, 2010L, 2010L, 2010L)
  res_unique <- whep:::.apl_resolve_fao_polity(u_areas, u_years)
  res_dup <- whep:::.apl_resolve_fao_polity(
    c(u_areas, u_areas),
    c(u_years, u_years)
  )
  testthat::expect_identical(
    res_unique,
    c("AUS-1901-2025", "ESP-1800-2025", NA_character_, NA_character_)
  )
  testthat::expect_identical(res_dup, c(res_unique, res_unique))

  # .fao_rl_to_wide(): aborts if any required column is missing.
  good_long <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2010L,
    item_code = 6620L,
    ha = 100
  )
  for (col in c("polity_code", "year", "item_code", "ha")) {
    testthat::expect_error(
      whep:::.fao_rl_to_wide(dplyr::select(good_long, -dplyr::all_of(col))),
      col
    )
  }

  # Empty raw FAO table returns typed 0-row output with/without uncertainty.
  empty_raw <- tibble::tibble(
    polity_code = character(),
    item_code = integer(),
    element = character(),
    unit = character(),
    year = integer(),
    value = numeric()
  )
  for (inc_u in c(FALSE, TRUE)) {
    out_empty <- whep::get_arable_permanent_land(
      years = 2010L,
      data = empty_raw,
      include_uncertainty = inc_u
    )
    testthat::expect_identical(nrow(out_empty), 0L)
    testthat::expect_true(all(
      c("polity_code", "year", "arable_ha", "permanent_ha", "cropland_ha") %in%
        names(out_empty)
    ))
    testthat::expect_identical("imputation_status" %in% names(out_empty), inc_u)
  }

  # Non-empty table with wrong Element or wrong Unit aborts whep_absent_label.
  bad_el <- dplyr::mutate(.apli_rl_panel(), element = "Harvested")
  bad_un <- dplyr::mutate(.apli_rl_panel(), unit = "ha")
  testthat::expect_error(
    whep::get_arable_permanent_land(years = 2010L, data = bad_el),
    class = "whep_absent_label"
  )
  testthat::expect_error(
    whep::get_arable_permanent_land(years = 2010L, data = bad_un),
    class = "whep_absent_label"
  )

  # Item code table and fodder code table invariants.
  testthat::expect_identical(
    whep:::.fao_rl_items(),
    c(cropland = 6620L, arable = 6621L, permanent = 6650L)
  )
  fod_codes <- whep:::.item_cbs_fodder()
  testthat::expect_true(all(c(2000L, 2001L, 2002L, 2003L) %in% fod_codes))
  testthat::expect_false(any(c(3002L, 2511L, 2560L) %in% fod_codes))
})

# 2. Pre-1961 LUH2 CFT decomposition, conservation, and backcast invariants ---

testthat::test_that("LUH2 CFT sums 5 crop states and conserves siblings", {
  # All 5 LUH2 crop states + non-crop states across ETH+ERI and SDN+SSD in
  # 1960-1961 (pre-split) plus an out-of-range 1970 row and NA year row.
  luh2_5 <- tibble::tribble(
    ~ISO3, ~Year, ~Land_Use, ~Area_Mha,
    "ETH", 1960L, "c3ann",   4.0,
    "ETH", 1960L, "c4ann",   3.0,
    "ETH", 1960L, "c3nfx",   1.0,
    "ETH", 1960L, "c3per",   0.6,
    "ETH", 1960L, "c4per",   0.4,
    "ETH", 1960L, "pastr",   12.0,
    "ETH", 1960L, "primf",   25.0,
    "ERI", 1960L, "c3ann",   0.5,
    "ERI", 1960L, "c4per",   0.2,
    "SDN", 1961L, "c3ann",   6.0,
    "SDN", 1961L, "c3per",   0.5,
    "SSD", 1961L, "c4ann",   2.0,
    "SSD", 1961L, "c4per",   0.3,
    "ETH", 1970L, "c3ann",   99.0,
    "ETH", NA_integer_, "c3ann", 50.0
  )

  cft <- whep:::.read_luh2_cft(luh2_5, max_year = 1961L)
  testthat::expect_identical(nrow(cft), 2L)
  testthat::expect_equal(cft$annual + cft$perennial, cft$luh2_cropland)

  # ETH + ERI in 1960 collapse onto ETH-1952-1993 with exact area conservation.
  eth <- cft[cft$polity_code == "ETH-1952-1993" & cft$year == 1960L, ]
  testthat::expect_equal(eth$annual, (4.0 + 3.0 + 1.0 + 0.5) * 1e6)
  testthat::expect_equal(eth$perennial, (0.6 + 0.4 + 0.2) * 1e6)
  testthat::expect_equal(eth$luh2_cropland, 9.7 * 1e6)

  # SDN + SSD in 1961 collapse onto SUD-1956-2011 with exact area conservation.
  sud <- cft[cft$polity_code == "SUD-1956-2011" & cft$year == 1961L, ]
  testthat::expect_equal(sud$annual, (6.0 + 2.0) * 1e6)
  testthat::expect_equal(sud$perennial, (0.5 + 0.3) * 1e6)
  testthat::expect_equal(sud$luh2_cropland, 8.8 * 1e6)

  # Empty max_year window returns typed 0-row data.table.
  cft_empty <- whep:::.read_luh2_cft(luh2_5, max_year = 1900L)
  testthat::expect_identical(nrow(cft_empty), 0L)
  testthat::expect_true(all(
    c("polity_code", "year", "annual", "perennial", "luh2_cropland") %in%
      names(cft_empty)
  ))

  # Missing Land_Use column aborts with whep_absent_label.
  testthat::expect_error(
    whep:::.read_luh2_cft(dplyr::select(luh2_5, -"Land_Use")),
    class = "whep_absent_label"
  )

  # Non-integer year in caller data.table is bridged without mutating caller.
  dt_num <- data.table::data.table(
    iso3c = c("ETH", "ERI"),
    year = c(1960, 1960),
    Area_Mha = c(2.0, 1.0)
  )
  bridged <- whep:::.luh2_bridge_iso3c_polity(dt_num)
  testthat::expect_true(is.double(dt_num$year))
  testthat::expect_identical(
    bridged$polity_code,
    c("ETH-1952-1993", "ETH-1952-1993")
  )
  # .luh2_national_states() conserves grassland area across ETH+ERI siblings.
  luh2_grass <- tibble::tribble(
    ~ISO3, ~Year, ~Land_Use, ~Area_Mha,
    "ETH", 1960L, "pastr",   10.0,
    "ETH", 1960L, "range",   15.0,
    "ERI", 1960L, "pastr",   1.5,
    "ERI", 1960L, "range",   2.5
  )
  nat_g <- whep:::.luh2_national_states(
    c("pastr", "range"),
    luh2_data = luh2_grass
  )
  testthat::expect_identical(nrow(nat_g), 1L)
  testthat::expect_identical(nat_g$polity_code, "ETH-1952-1993")
  testthat::expect_equal(nat_g$luh2_ha, 29.0 * 1e6)
})

testthat::test_that("legacy LUH2 backcast obeys continuity and bounds", {
  fao_anc <- tibble::tribble(
    ~polity_code,    ~item_code, ~element, ~unit,     ~year, ~value,
    "ESP-1800-2025", 6620L,      "Area",   "1000 ha", 1961L, 10000,
    "ESP-1800-2025", 6621L,      "Area",   "1000 ha", 1961L, 7000,
    "FRA-1919-2025", 6620L,      "Area",   "1000 ha", 1961L, 8000,
    "FRA-1919-2025", 6621L,      "Area",   "1000 ha", 1961L, 8000,
    "MHL-1874-2025", 6620L,      "Area",   "1000 ha", 1961L, 500,
    "MHL-1874-2025", 6621L,      "Area",   "1000 ha", 1961L, 0,
    "TUN-1881-2025", 6620L,      "Area",   "1000 ha", 1961L, 4000,
    "TUN-1881-2025", 6621L,      "Area",   "1000 ha", 1961L, 2400
  )

  # ESP 1960 == 1961 (exact continuity test); ESP 1959 == 0 cropland (dropped);
  # FRA has 0% FAO permanent in 1961 (must stay 0% pre-1961);
  # MHL has 100% FAO permanent in 1961 (drops below 1 when LUH2 share drops,
  # clamps at 1 when LUH2 share rises);
  # TUN has 0 LUH2 cropland in 1961 (no backcast, no Inf/NaN).
  luh2_edge <- tibble::tribble(
    ~polity_code,    ~year, ~Land_Use, ~Area_Mha,
    "ESP-1800-2025", 1958L, "c3ann",   6.0,
    "ESP-1800-2025", 1958L, "c3per",   2.0,
    "ESP-1800-2025", 1959L, "c3ann",   0.0,
    "ESP-1800-2025", 1959L, "c3per",   0.0,
    "ESP-1800-2025", 1960L, "c3ann",   7.0,
    "ESP-1800-2025", 1960L, "c3per",   3.0,
    "ESP-1800-2025", 1961L, "c3ann",   7.0,
    "ESP-1800-2025", 1961L, "c3per",   3.0,
    "FRA-1919-2025", 1958L, "c3ann",   5.0,
    "FRA-1919-2025", 1958L, "c3per",   5.0,
    "FRA-1919-2025", 1961L, "c3ann",   9.0,
    "FRA-1919-2025", 1961L, "c3per",   1.0,
    "MHL-1874-2025", 1958L, "c3ann",   6.0,
    "MHL-1874-2025", 1958L, "c3per",   4.0,
    "MHL-1874-2025", 1960L, "c3ann",   2.0,
    "MHL-1874-2025", 1960L, "c3per",   8.0,
    "MHL-1874-2025", 1961L, "c3ann",   4.0,
    "MHL-1874-2025", 1961L, "c3per",   6.0,
    "TUN-1881-2025", 1960L, "c3ann",   2.0,
    "TUN-1881-2025", 1961L, "c3ann",   0.0
  )

  out <- whep::get_arable_permanent_land(
    years = 1958L:1961L,
    data = fao_anc,
    luh2_data = luh2_edge
  )
  .apli_assert_land_identity(out)

  # Exact 1961 splice continuity for ESP 1960 vs 1961.
  esp60 <- out[out$polity_code == "ESP-1800-2025" & out$year == 1960L, ]
  esp61 <- out[out$polity_code == "ESP-1800-2025" & out$year == 1961L, ]
  testthat::expect_equal(esp60$arable_ha, esp61$arable_ha)
  testthat::expect_equal(esp60$permanent_ha, esp61$permanent_ha)
  testthat::expect_equal(esp60$cropland_ha, esp61$cropland_ha)

  # Zero-cropland pre-1961 year (ESP 1959) dropped; 1958 retained.
  esp_yrs <- out$year[out$polity_code == "ESP-1800-2025"]
  testthat::expect_identical(esp_yrs, c(1958L, 1960L, 1961L))

  # Zero-perennial FAO 1961 anchor (FRA) stays 0% permanent pre-1961.
  fra58 <- out[out$polity_code == "FRA-1919-2025" & out$year == 1958L, ]
  testthat::expect_equal(fra58$permanent_ha, 0)
  testthat::expect_equal(fra58$arable_ha, fra58$cropland_ha)

  # All-perennial FAO 1961 anchor (MHL): 1960 clamps to 1.0, 1958 scales to 2/3.
  mhl60 <- out[out$polity_code == "MHL-1874-2025" & out$year == 1960L, ]
  testthat::expect_equal(mhl60$arable_ha, 0)
  testthat::expect_equal(mhl60$permanent_ha, mhl60$cropland_ha)
  mhl58 <- out[out$polity_code == "MHL-1874-2025" & out$year == 1958L, ]
  testthat::expect_equal(
    mhl58$permanent_ha / mhl58$cropland_ha,
    (0.4 / 0.6),
    tolerance = 1e-12
  )

  # Zero LUH2 cropland in 1961 (TUN) receives no pre-1961 backcast.
  testthat::expect_identical(
    out$year[out$polity_code == "TUN-1881-2025"],
    1961L
  )

  # LUH2 scale invariance: multiplying all LUH2 areas by 7.3 changes nothing.
  out_luh2_scaled <- whep::get_arable_permanent_land(
    years = 1958L:1961L,
    data = fao_anc,
    luh2_data = dplyr::mutate(luh2_edge, Area_Mha = .data$Area_Mha * 7.3)
  )
  testthat::expect_equal(
    out_luh2_scaled$arable_ha,
    out$arable_ha,
    tolerance = 1e-8
  )
  testthat::expect_equal(
    out_luh2_scaled$permanent_ha,
    out$permanent_ha,
    tolerance = 1e-8
  )
  testthat::expect_equal(
    out_luh2_scaled$cropland_ha,
    out$cropland_ha,
    tolerance = 1e-8
  )

  # FAO degree-1 homogeneity: scaling FAO 1961 by 3.5 scales pre-1961 by 3.5.
  out_fao_scaled <- whep::get_arable_permanent_land(
    years = 1958L:1961L,
    data = dplyr::mutate(fao_anc, value = .data$value * 3.5),
    luh2_data = luh2_edge
  )
  testthat::expect_equal(
    out_fao_scaled$cropland_ha,
    out$cropland_ha * 3.5,
    tolerance = 1e-8
  )
  testthat::expect_equal(
    out_fao_scaled$arable_ha,
    out$arable_ha * 3.5,
    tolerance = 1e-8
  )
  testthat::expect_equal(
    out_fao_scaled$permanent_ha,
    out$permanent_ha * 3.5,
    tolerance = 1e-8
  )
})

testthat::test_that("legacy guards enforce inclusive bounds and max_jump", {
  # .apl_validate_breaks() and .apl_breaks_tbl() contracts.
  testthat::expect_null(whep:::.apl_validate_breaks(NULL))
  testthat::expect_null(whep:::.apl_validate_breaks(numeric(0)))
  testthat::expect_identical(
    whep:::.apl_validate_breaks(c(2000, 1958, 2000)),
    c(1958, 2000)
  )
  testthat::expect_null(whep:::.apl_breaks_tbl(NULL))
  testthat::expect_null(whep:::.apl_breaks_tbl(numeric(0)))
  testthat::expect_identical(
    whep:::.apl_breaks_tbl(c(1958, 2000)),
    tibble::tibble(year = c(1958L, 2000L))
  )
  testthat::expect_error(whep:::.apl_validate_breaks(c(1958, -Inf)))
  testthat::expect_error(whep:::.apl_validate_breaks(c(1958, NaN)))
  empty_pre <- data.table::data.table(
    polity_code = character(),
    year = integer(),
    luh2_cropland = numeric(),
    luh2_crop1961 = numeric()
  )
  testthat::expect_identical(
    nrow(whep:::.apl_apply_legacy_guards(empty_pre, 1961L, 5, 2, 1958)),
    0L
  )

  pre <- data.table::data.table(
    polity_code = rep("ESP-1800-2025", 6L),
    year = c(1955L, 1956L, 1957L, 1958L, 1959L, 1960L),
    luh2_cropland = c(100, 100, 300, 200, 50, 25),
    luh2_crop1961 = rep(100, 6L)
  )

  # max_gap = 3 keeps 1958, 1959, 1960 inclusively; excludes 1957.
  g3 <- whep:::.apl_apply_legacy_guards(pre, 1961L, 3, Inf, NULL)
  testthat::expect_identical(g3$year, c(1958L, 1959L, 1960L))

  # Post-anchor breaks (> 1961) never clip pre-1961 rows.
  b_post <- whep:::.apl_apply_legacy_guards(pre, 1961L, Inf, Inf, c(1975, 2000))
  testthat::expect_identical(b_post$year, pre$year)

  # Mixed breaks cut inclusively at max(breaks[breaks <= 1961]) == 1958.
  b_mix <- whep:::.apl_apply_legacy_guards(
    pre,
    1961L,
    Inf,
    Inf,
    c(1950, 1958, 1990)
  )
  testthat::expect_identical(b_mix$year, c(1958L, 1959L, 1960L))

  # Symmetric max_jump = 2 keeps ratio 2.0 (1958) and 0.5 (1959), drops
  # upward 3.0 (1957) and downward 0.25 (1960).
  j2 <- whep:::.apl_apply_legacy_guards(pre, 1961L, Inf, 2, NULL)
  testthat::expect_identical(j2$year, c(1955L, 1956L, 1958L, 1959L))
})

testthat::test_that("panel backcast, peers, interior gaps, and max_jump hold", {
  # .apl_polity_regions() maps known polities to real regions and unknown/NA
  # to "__global__".
  regs <- whep:::.apl_polity_regions(c(
    "ESP-1800-2025",
    "FRA-1919-2025",
    "TUN-1881-2025",
    "NO_SUCH-2000",
    NA_character_
  ))
  testthat::expect_identical(
    regs,
    c(
      "OECD Europe",
      "OECD Europe",
      "Northern Africa",
      "__global__",
      "__global__"
    )
  )

  # .apl_panel_max_jump(): symmetric guard on interior imputed rows only,
  # independent across groups, leaving observed/forward/backward untouched.
  res_dt <- data.table::data.table(
    polity_code = c(
      rep("ESP-1800-2025", 5L),
      rep("FRA-1919-2025", 4L)
    ),
    year = c(2009L, 2010L, 2011L, 2012L, 2013L, 2010L, 2011L, 2012L, 2013L),
    value_raw = c(NA, 100, NA, 400, NA, 200, NA, 250, NA),
    cropland_ha = c(90, 100, 200, 400, 420, 200, 225, 250, 260),
    gap_position = c(
      "backward",
      "observed",
      "interior",
      "observed",
      "forward",
      "observed",
      "interior",
      "observed",
      "forward"
    ),
    status = c(
      "imputed",
      "observed",
      "imputed",
      "observed",
      "imputed",
      "observed",
      "imputed",
      "observed",
      "imputed"
    ),
    sd_log = c(0.1, 0, 0.2, 0, 0.1, 0, 0.15, 0, 0.1),
    lower = c(80, 100, 150, 400, 380, 200, 190, 250, 230),
    upper = c(100, 100, 250, 400, 460, 200, 260, 250, 290)
  )
  mj <- whep:::.apl_panel_max_jump(
    data.table::copy(res_dt),
    by_cols = "polity_code",
    val_nm = "cropland_ha",
    max_jump = 2
  )
  # ESP interior row (100 -> 400, ratio 4 > 2) suppressed to NA / beyond_cap.
  esp11 <- mj[polity_code == "ESP-1800-2025" & year == 2011L]
  testthat::expect_true(is.na(esp11$cropland_ha))
  testthat::expect_identical(esp11$status, "beyond_cap")
  testthat::expect_true(is.na(esp11$sd_log) && is.na(esp11$lower))
  # ESP backward (2009) and forward (2013) untouched; FRA interior (ratio 1.25)
  # untouched.
  testthat::expect_equal(
    mj[polity_code == "ESP-1800-2025" & year == 2009L]$cropland_ha,
    90
  )
  testthat::expect_equal(
    mj[polity_code == "ESP-1800-2025" & year == 2013L]$cropland_ha,
    420
  )
  testthat::expect_equal(
    mj[polity_code == "FRA-1919-2025" & year == 2011L]$cropland_ha,
    225
  )
  # max_jump = Inf and 0-row table are clean no-ops.
  mj_inf <- whep:::.apl_panel_max_jump(
    data.table::copy(res_dt),
    "polity_code",
    "cropland_ha",
    Inf
  )
  testthat::expect_equal(mj_inf$cropland_ha, res_dt$cropland_ha)
  testthat::expect_identical(
    nrow(whep:::.apl_panel_max_jump(
      res_dt[0L],
      "polity_code",
      "cropland_ha",
      2
    )),
    0L
  )

  # Panel backcast across genuine OECD Europe polities for all 4 panel methods.
  fao_eu <- .apli_oecd_fao()
  luh2_eu <- .apli_oecd_luh2()
  ref_obs <- whep::get_arable_permanent_land(
    years = 1961L:1966L,
    data = fao_eu
  )

  for (m in c("ssm_proxy", "monotone_cubic", "kalman_llt", "ssm_peer")) {
    out <- whep::get_arable_permanent_land(
      years = 1955L:1966L,
      data = fao_eu,
      luh2_data = luh2_eu,
      imputation_method = m,
      include_uncertainty = TRUE
    )
    .apli_assert_land_identity(out)
    # No internal .apl_* helper columns leak into public output.
    testthat::expect_false(any(startsWith(names(out), ".apl_")))
    # Observed FAO rows are bitwise preserved (Policy 8).
    obs <- out[out$year >= 1961L, ]
    testthat::expect_equal(obs$cropland_ha, ref_obs$cropland_ha)
    testthat::expect_equal(obs$arable_ha, ref_obs$arable_ha)
    testthat::expect_equal(obs$permanent_ha, ref_obs$permanent_ha)
    testthat::expect_true(all(obs$imputation_status == "observed"))
    testthat::expect_true(all(obs$value_sd_log == 0))
    testthat::expect_equal(obs$value_lower, obs$cropland_ha)
    testthat::expect_equal(obs$value_upper, obs$cropland_ha)

    # Probabilistic methods show wider uncertainty further back from 1961.
    if (m %in% c("ssm_proxy", "kalman_llt", "ssm_peer")) {
      esp_pre <- out[
        out$polity_code == "ESP-1800-2025" & out$year %in% c(1955L, 1960L),
      ]
      esp_pre <- esp_pre[order(esp_pre$year), ]
      testthat::expect_true(all(
        esp_pre$value_lower > 0 &
          esp_pre$value_lower < esp_pre$cropland_ha &
          esp_pre$cropland_ha < esp_pre$value_upper
      ))
      testthat::expect_gt(
        esp_pre$value_sd_log[[1L]],
        esp_pre$value_sd_log[[2L]]
      )
    }
  }

  # ssm_proxy cleanly drops a polity whose 1961 LUH2 cropland is zero.
  luh2_zero61 <- dplyr::mutate(
    luh2_eu,
    Area_Mha = dplyr::if_else(
      .data$polity_code == "PRT-1800-2025" & .data$year == 1961L,
      0,
      .data$Area_Mha
    )
  )
  out_z61 <- whep::get_arable_permanent_land(
    years = 1958L:1966L,
    data = fao_eu,
    luh2_data = luh2_zero61,
    imputation_method = "ssm_proxy"
  )
  testthat::expect_false(any(
    out_z61$polity_code == "PRT-1800-2025" & out_z61$year < 1961L
  ))
  testthat::expect_true(any(
    out_z61$polity_code == "ESP-1800-2025" & out_z61$year < 1961L
  ))

  # Interior FAO gap filling for kalman_llt and ssm_peer preserves single-year
  # polities and never extrapolates past post-1961 endpoints.
  fao_int <- dplyr::filter(
    fao_eu,
    !(.data$polity_code == "ESP-1800-2025" & .data$year %in% c(1963L, 1964L))
  ) |>
    dplyr::bind_rows(tibble::tribble(
      ~polity_code,    ~item_code, ~element, ~unit,     ~year, ~value,
      "TUN-1881-2025", 6620L,      "Area",   "1000 ha", 1962L, 4000,
      "TUN-1881-2025", 6621L,      "Area",   "1000 ha", 1962L, 2800
    ))
  for (m in c("kalman_llt", "ssm_peer")) {
    filled <- whep::get_arable_permanent_land(
      years = 1961L:1968L,
      data = fao_int,
      imputation_method = m
    )
    .apli_assert_land_identity(filled)
    # Single-year TUN stays at 1962 only; no polity extrapolated into 1967-1968.
    testthat::expect_identical(
      filled$year[filled$polity_code == "TUN-1881-2025"],
      1962L
    )
    testthat::expect_false(any(filled$year > 1966L))
    esp_gap <- filled[
      filled$polity_code == "ESP-1800-2025" &
        filled$year %in% c(1963L, 1964L),
    ]
    testthat::expect_identical(nrow(esp_gap), 2L)
    testthat::expect_true(all(esp_gap$source == paste0("fao_", m)))
  }
})

# 3. Fallow-inclusive extension conservation, bounds, and netting invariants --

testthat::test_that("fallow extension obeys conservation and bounds", {
  testthat::skip_if_not_installed("pointblank")

  items <- .apli_items()
  # Three regimes in one panel:
  # ESP 2019: fallow regime (base arable 600 < target 1000 - 150 tg = 850)
  # FRA 2019: exact match (base arable 800 == target 800)
  # ITA 2019: overshoot / multi-cropping (base arable 1000 > target 600)
  base <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2019L, "ESP-1800-2025", 2511L,          400,
    2019L, "ESP-1800-2025", 2513L,          200,
    2019L, "ESP-1800-2025", 2560L,          150,
    2019L, "ESP-1800-2025", 2611L,          50,
    2019L, "FRA-1919-2025", 2511L,          500,
    2019L, "FRA-1919-2025", 2513L,          300,
    2019L, "FRA-1919-2025", 2560L,          120,
    2019L, "ITA-1947-2025", 2511L,          600,
    2019L, "ITA-1947-2025", 2513L,          400,
    2019L, "ITA-1947-2025", 2560L,          100,
    2019L, "ITA-1947-2025", 2611L,          300
  )
  ap <- tibble::tribble(
    ~polity_code,    ~year, ~arable_ha, ~permanent_ha,
    "ESP-1800-2025", 2019L, 1000,       300,
    "FRA-1919-2025", 2019L, 800,        240,
    "ITA-1947-2025", 2019L, 600,        200
  )
  tg <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs_code, ~impact_u,
    "ESP-1800-2025", 2019L, 3002L,          100,
    "ESP-1800-2025", 2019L, 3002L,          50,
    "ESP-1800-2025", 2019L, 3001L,          9999
  )

  out <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap,
    base_extension = base,
    temporary_grassland = tg,
    items_prod_full = items
  )

  pointblank::expect_col_exists(
    out,
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "impact_u",
      "method_land",
      "method_temp_grassland",
      "method_fodder",
      "method_unsupported_target",
      "temp_grassland_netted_ha",
      "temp_grassland_source",
      "fodder_coverage"
    )
  )
  pointblank::expect_col_vals_gt(out, impact_u, 0)
  pointblank::expect_col_vals_equal(out, method_land, "fao_arable_fallow")

  # Exact land conservation per (polity_code, year):
  # arable + temp_grassland_netted_ha == FAO arable_ha,
  # perennial == FAO permanent_ha,
  # total + temp_grassland_netted_ha == FAO cropland.
  per_codes <- c(2560L, 2611L)
  summary_tbl <- out |>
    dplyr::mutate(
      is_per = .data$item_cbs_code %in% per_codes
    ) |>
    dplyr::summarise(
      arable_out = sum(.data$impact_u[!.data$is_per]),
      perm_out = sum(.data$impact_u[.data$is_per]),
      total_out = sum(.data$impact_u),
      tg_net = dplyr::first(.data$temp_grassland_netted_ha),
      .by = c("polity_code", "year")
    ) |>
    dplyr::left_join(ap, by = c("polity_code", "year"))

  testthat::expect_equal(
    summary_tbl$arable_out + summary_tbl$tg_net,
    summary_tbl$arable_ha,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    summary_tbl$perm_out,
    summary_tbl$permanent_ha,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    summary_tbl$total_out + summary_tbl$tg_net,
    summary_tbl$arable_ha + summary_tbl$permanent_ha,
    tolerance = 1e-10
  )

  # Multiple CBS 3002 rows summed to 150 while CBS 3001 (9999) was ignored.
  esp_tg <- unique(out$temp_grassland_netted_ha[
    out$polity_code == "ESP-1800-2025"
  ])
  testthat::expect_equal(esp_tg, 150)

  # Fallow regime (ESP): every arable crop strictly >= base; total added
  # fallow == 850 - 600 == 250; default fallow preserves base arable shares.
  esp_ar <- out[
    out$polity_code == "ESP-1800-2025" & !out$item_cbs_code %in% per_codes,
  ]
  esp_base_ar <- base[
    base$polity_code == "ESP-1800-2025" & !base$item_cbs_code %in% per_codes,
  ]
  testthat::expect_true(all(esp_ar$impact_u >= esp_base_ar$impact_u))
  testthat::expect_equal(
    sum(esp_ar$impact_u - esp_base_ar$impact_u),
    250,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    esp_ar$impact_u / sum(esp_ar$impact_u),
    esp_base_ar$impact_u / sum(esp_base_ar$impact_u),
    tolerance = 1e-12
  )

  # Exact match regime (FRA): arable crops are an exact fixed point.
  fra_ar <- out[
    out$polity_code == "FRA-1919-2025" & !out$item_cbs_code %in% per_codes,
  ]
  testthat::expect_equal(fra_ar$impact_u, c(500, 300), tolerance = 1e-12)

  # Overshoot regime (ITA): every arable crop contracts by exact 600/1000 = 0.6,
  # and arbitrary valid fallow_weights leave overshoot & exact-match identical.
  ita_ar <- out[
    out$polity_code == "ITA-1947-2025" & !out$item_cbs_code %in% per_codes,
  ]
  testthat::expect_equal(ita_ar$impact_u, c(360, 240), tolerance = 1e-12)

  wt_skew <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~weight,
    "FRA-1919-2025", 2511L,          100,
    "FRA-1919-2025", 2513L,          1,
    "ITA-1947-2025", 2511L,          1,
    "ITA-1947-2025", 2513L,          99
  )
  out_w <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap,
    base_extension = base,
    fallow_weights = wt_skew,
    temporary_grassland = tg,
    items_prod_full = items
  )
  testthat::expect_equal(
    out_w[out_w$polity_code %in% c("FRA-1919-2025", "ITA-1947-2025"), ],
    out[out$polity_code %in% c("FRA-1919-2025", "ITA-1947-2025"), ],
    tolerance = 1e-12
  )

  # Perennial within-group shares preserved across all polities.
  esp_pe <- out[
    out$polity_code == "ESP-1800-2025" & out$item_cbs_code %in% per_codes,
  ]
  testthat::expect_equal(esp_pe$impact_u, c(225, 75), tolerance = 1e-12)
  ita_pe <- out[
    out$polity_code == "ITA-1947-2025" & out$item_cbs_code %in% per_codes,
  ]
  testthat::expect_equal(ita_pe$impact_u, c(50, 150), tolerance = 1e-12)
})

testthat::test_that("fallow weights obey invariance and orthogonality", {
  items <- .apli_items()
  base <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2019L, "ESP-1800-2025", 2511L,          300,
    2019L, "ESP-1800-2025", 2513L,          100,
    2019L, "ESP-1800-2025", 2514L,          100,
    2019L, "ESP-1800-2025", 2560L,          120,
    2019L, "ESP-1800-2025", 2611L,          80,
    2019L, "FRA-1919-2025", 2511L,          300,
    2019L, "FRA-1919-2025", 2513L,          100,
    2019L, "ITA-1947-2025", 2511L,          300,
    2019L, "ITA-1947-2025", 2513L,          100,
    2019L, "PRT-1800-2025", 2511L,          300,
    2019L, "PRT-1800-2025", 2513L,          100
  )
  ap <- tibble::tribble(
    ~polity_code,    ~year, ~arable_ha, ~permanent_ha,
    "ESP-1800-2025", 2019L, 900,        400,
    "FRA-1919-2025", 2019L, 800,        0,
    "ITA-1947-2025", 2019L, 800,        0,
    "PRT-1800-2025", 2019L, 800,        0
  )
  # ESP: valid weights with 0 on 2513 and NA on 2514 (treated as 0, NOT
  # fallback!) plus ignored perennial weight on 2560.
  # FRA: all-zero weights -> fallback to cropped area (3:1).
  # ITA: -Inf weight -> fallback to cropped area (3:1).
  # PRT: all-NA weights -> fallback to cropped area (3:1).
  wt <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~weight,
    "ESP-1800-2025", 2511L,          4,
    "ESP-1800-2025", 2513L,          0,
    "ESP-1800-2025", 2514L,          NA_real_,
    "ESP-1800-2025", 2560L,          500,
    "FRA-1919-2025", 2511L,          0,
    "FRA-1919-2025", 2513L,          0,
    "ITA-1947-2025", 2511L,          -Inf,
    "ITA-1947-2025", 2513L,          2,
    "PRT-1800-2025", 2511L,          NA_real_,
    "PRT-1800-2025", 2513L,          NA_real_
  )

  out <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap,
    base_extension = base,
    fallow_weights = wt,
    temporary_grassland = .apli_empty_tg(),
    items_prod_full = items
  )

  # ESP: fallow 400 goes 100% to 2511; zero-weight 2513 & NA-weight 2514 stay
  # unchanged at 100; perennials unaffected by weight 500 on 2560.
  esp <- out[out$polity_code == "ESP-1800-2025", ]
  testthat::expect_equal(
    esp$impact_u[match(
      c(2511L, 2513L, 2514L, 2560L, 2611L),
      esp$item_cbs_code
    )],
    c(700, 100, 100, 240, 160),
    tolerance = 1e-12
  )

  # FRA (all-zero), ITA (-Inf), PRT (all-NA) independently fall back to 3:1.
  for (pol in c("FRA-1919-2025", "ITA-1947-2025", "PRT-1800-2025")) {
    sub <- out[out$polity_code == pol, ]
    testthat::expect_equal(
      sub$impact_u[match(c(2511L, 2513L), sub$item_cbs_code)],
      c(600, 200),
      tolerance = 1e-12
    )
  }

  # Weight scale invariance: multiplying weights by 17.5 gives identical output.
  out_scaled_w <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap,
    base_extension = base,
    fallow_weights = dplyr::mutate(wt, weight = .data$weight * 17.5),
    temporary_grassland = .apli_empty_tg(),
    items_prod_full = items
  )
  testthat::expect_equal(out_scaled_w$impact_u, out$impact_u, tolerance = 1e-12)

  # Perennial scale invariance & arable-perennial orthogonality.
  base_pe_scaled <- dplyr::mutate(
    base,
    impact_u = dplyr::if_else(
      .data$item_cbs_code %in% c(2560L, 2611L),
      .data$impact_u * 4.2,
      .data$impact_u
    )
  )
  out_pe_scaled <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap,
    base_extension = base_pe_scaled,
    fallow_weights = wt,
    temporary_grassland = .apli_empty_tg(),
    items_prod_full = items
  )
  testthat::expect_equal(
    out_pe_scaled$impact_u,
    out$impact_u,
    tolerance = 1e-12
  )

  # Changing permanent_ha never changes arable impact_u; changing arable_ha
  # never changes perennial impact_u.
  ap_perm_chg <- dplyr::mutate(ap, permanent_ha = .data$permanent_ha * 2)
  out_p_chg <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap_perm_chg,
    base_extension = base,
    fallow_weights = wt,
    temporary_grassland = .apli_empty_tg(),
    items_prod_full = items
  )
  testthat::expect_equal(
    out_p_chg$impact_u[!out_p_chg$item_cbs_code %in% c(2560L, 2611L)],
    out$impact_u[!out$item_cbs_code %in% c(2560L, 2611L)],
    tolerance = 1e-12
  )

  ap_arab_chg <- dplyr::mutate(ap, arable_ha = .data$arable_ha + 300)
  out_a_chg <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap_arab_chg,
    base_extension = base,
    fallow_weights = wt,
    temporary_grassland = .apli_empty_tg(),
    items_prod_full = items
  )
  testthat::expect_equal(
    out_a_chg$impact_u[out_a_chg$item_cbs_code %in% c(2560L, 2611L)],
    out$impact_u[out$item_cbs_code %in% c(2560L, 2611L)],
    tolerance = 1e-12
  )

  # Permutation invariance across all 4 input tables.
  out_perm <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap[rev(seq_len(nrow(ap))), ],
    base_extension = base[rev(seq_len(nrow(base))), ],
    fallow_weights = wt[rev(seq_len(nrow(wt))), ],
    temporary_grassland = .apli_empty_tg(),
    items_prod_full = items[rev(seq_len(nrow(items))), ]
  )
  testthat::expect_identical(out_perm, out)
  # Static area_code weights expand across base_years with year-aware polity
  # resolution (Germany 79: 1989 -> DEU-1949-1990, 1991 -> DEU-1990-2025),
  # drop unmapped aggregate 351, and strip perennial codes cleanly.
  wt_area_stat <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~weight,
    79L,        2511L,          3,
    79L,        2560L,          9,
    351L,       2511L,          5
  )
  prep_wt <- whep:::.apl_prepare_fallow_weights(
    wt_area_stat,
    perennial_codes = c(2560L, 2611L),
    base_years = c(1989L, 1991L)
  )
  testthat::expect_false(any(prep_wt$item_cbs_code == 2560L))
  testthat::expect_setequal(
    paste(prep_wt$polity_code, prep_wt$year),
    c("DEU-1949-1990 1989", "DEU-1990-2025 1991")
  )
})

testthat::test_that("NaN fallow weights trigger cropped-area fallback while NA_real_ stays zero", {
  items <- .apli_items()
  base <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2019L, "ESP-1800-2025", 2511L,          300,
    2019L, "ESP-1800-2025", 2513L,          100,
    2019L, "FRA-1919-2025", 2511L,          300,
    2019L, "FRA-1919-2025", 2513L,          100,
    2019L, "ITA-1947-2025", 2511L,          300,
    2019L, "ITA-1947-2025", 2513L,          100,
    2019L, "PRT-1800-2025", 2511L,          300,
    2019L, "PRT-1800-2025", 2513L,          100
  )
  ap <- tibble::tribble(
    ~polity_code,    ~year, ~arable_ha, ~permanent_ha,
    "ESP-1800-2025", 2019L, 800,        0,
    "FRA-1919-2025", 2019L, 800,        0,
    "ITA-1947-2025", 2019L, 800,        0,
    "PRT-1800-2025", 2019L, 800,        0
  )
  # ESP: NaN alongside positive weight -> fallback to cropped area (3:1).
  # FRA: Inf alongside positive weight -> fallback to cropped area (3:1).
  # ITA: -Inf alongside positive weight -> fallback to cropped area (3:1).
  # PRT: genuine NA_real_ alongside positive weight -> treated as 0 (NOT
  #      fallback), so all 400 ha fallow goes to 2513.
  wt_stat <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~weight,
    "ESP-1800-2025", 2511L,          NaN,
    "ESP-1800-2025", 2513L,          2,
    "FRA-1919-2025", 2511L,          Inf,
    "FRA-1919-2025", 2513L,          2,
    "ITA-1947-2025", 2511L,          -Inf,
    "ITA-1947-2025", 2513L,          2,
    "PRT-1800-2025", 2511L,          NA_real_,
    "PRT-1800-2025", 2513L,          2
  )

  out <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap,
    base_extension = base,
    fallow_weights = wt_stat,
    temporary_grassland = .apli_empty_tg(),
    items_prod_full = items
  )

  for (pol in c("ESP-1800-2025", "FRA-1919-2025", "ITA-1947-2025")) {
    sub <- out[out$polity_code == pol, ]
    testthat::expect_equal(
      sub$impact_u[match(c(2511L, 2513L), sub$item_cbs_code)],
      c(600, 200),
      tolerance = 1e-12
    )
  }
  prt <- out[out$polity_code == "PRT-1800-2025", ]
  testthat::expect_equal(
    prt$impact_u[match(c(2511L, 2513L), prt$item_cbs_code)],
    c(300, 500),
    tolerance = 1e-12
  )

  # Year-varying weights: NaN in 2019 triggers fallback for 2019 only, leaving
  # 2020 with valid weights unaffected.
  base_yr <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2019L, "ESP-1800-2025", 2511L,          300,
    2019L, "ESP-1800-2025", 2513L,          100,
    2020L, "ESP-1800-2025", 2511L,          300,
    2020L, "ESP-1800-2025", 2513L,          100
  )
  ap_yr <- tibble::tribble(
    ~polity_code,    ~year, ~arable_ha, ~permanent_ha,
    "ESP-1800-2025", 2019L, 800,        0,
    "ESP-1800-2025", 2020L, 800,        0
  )
  wt_yr <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs_code, ~weight,
    "ESP-1800-2025", 2019L, 2511L,          NaN,
    "ESP-1800-2025", 2019L, 2513L,          2,
    "ESP-1800-2025", 2020L, 2511L,          1,
    "ESP-1800-2025", 2020L, 2513L,          3
  )
  out_yr <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap_yr,
    base_extension = base_yr,
    fallow_weights = wt_yr,
    temporary_grassland = .apli_empty_tg(),
    items_prod_full = items
  )
  y19 <- out_yr[out_yr$year == 2019L, ]
  testthat::expect_equal(
    y19$impact_u[match(c(2511L, 2513L), y19$item_cbs_code)],
    c(600, 200),
    tolerance = 1e-12
  )
  y20 <- out_yr[out_yr$year == 2020L, ]
  testthat::expect_equal(
    y20$impact_u[match(c(2511L, 2513L), y20$item_cbs_code)],
    c(400, 400),
    tolerance = 1e-12
  )
})

testthat::test_that("temp grassland netting handles clamping and 5 bases", {
  # .temp_grassland_unsourced() tags "none" as "not_netted", others "absent".
  testthat::expect_identical(
    whep:::.temp_grassland_unsourced("none"),
    "not_netted"
  )
  for (b in c("modelled", "modelled_then_fao", "fao_official", "fao_all")) {
    testthat::expect_identical(whep:::.temp_grassland_unsourced(b), "absent")
  }
  items <- .apli_items()
  # ESP (area 203): modelled CBS 3002 = 200, FAO 6633 official = 500
  # FRA (area 68):  no modelled, FAO 6633 official = 0 (measured zero!)
  # ITA (area 106): no modelled, FAO 6633 imputed ("I") = 300 only
  # PRT (area 174): modelled CBS 3002 = 1200 > arable 1000 (overshoot!)
  # TUN (area 222): modelled CBS 3002 = 500 == arable 500 (exact boundary)
  base <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2019L, "ESP-1800-2025", 2511L,          600,
    2019L, "FRA-1919-2025", 2511L,          600,
    2019L, "ITA-1947-2025", 2511L,          600,
    2019L, "PRT-1800-2025", 2511L,          600,
    2019L, "PRT-1800-2025", 2560L,          150,
    2019L, "TUN-1881-2025", 2511L,          400,
    2019L, "TUN-1881-2025", 2560L,          200
  )
  ap <- tibble::tribble(
    ~polity_code,    ~year, ~arable_ha, ~permanent_ha,
    "ESP-1800-2025", 2019L, 1000,       0,
    "FRA-1919-2025", 2019L, 1000,       0,
    "ITA-1947-2025", 2019L, 1000,       0,
    "PRT-1800-2025", 2019L, 1000,       150,
    "TUN-1881-2025", 2019L, 500,        200
  )
  tg_mod <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs_code, ~impact_u,
    "ESP-1800-2025", 2019L, 3002L,          200,
    "PRT-1800-2025", 2019L, 3002L,          1200,
    "TUN-1881-2025", 2019L, 3002L,          500
  )
  fao_6633 <- tibble::tribble(
    ~"Area Code", ~"Item Code", ~Element, ~Unit,     ~Year, ~Value, ~Flag,
    203L,         6633L,        "Area",   "1000 ha", 2019L, 0.5,    "A",
    68L,          6633L,        "Area",   "1000 ha", 2019L, 0.0,    "A",
    106L,         6633L,        "Area",   "1000 ha", 2019L, 0.3,    "I"
  )

  # Overshoot warning fires for PRT (1200 > 1000), NOT for TUN (500 == 500).
  testthat::expect_warning(
    out_mod <- whep::build_fao_arable_fallow_extension(
      arable_permanent = ap,
      base_extension = base,
      temporary_grassland = tg_mod,
      items_prod_full = items,
      temp_grassland_basis = "modelled"
    ),
    "PRT-1800-2025/2019"
  )
  # PRT arable clamped to 0 -> arable row dropped, perennial survives,
  # temp_grassland_netted_ha clamped at 1000 (not 1200).
  prt <- out_mod[out_mod$polity_code == "PRT-1800-2025", ]
  testthat::expect_identical(prt$item_cbs_code, 2560L)
  testthat::expect_equal(prt$impact_u, 150)
  testthat::expect_equal(prt$temp_grassland_netted_ha, 1000)

  # TUN exact boundary (500 == 500) emits no warning on its own.
  testthat::expect_no_warning(
    out_tun <- whep::build_fao_arable_fallow_extension(
      arable_permanent = ap[ap$polity_code == "TUN-1881-2025", ],
      base_extension = base[base$polity_code == "TUN-1881-2025", ],
      temporary_grassland = tg_mod[tg_mod$polity_code == "TUN-1881-2025", ],
      items_prod_full = items,
      temp_grassland_basis = "modelled"
    )
  )
  testthat::expect_identical(out_tun$item_cbs_code, 2560L)
  testthat::expect_equal(out_tun$temp_grassland_netted_ha, 500)

  # modelled_then_fao: ESP keeps modelled (200), FRA gets official 6633 (0,
  # tagged fao_6633_official), ITA stays absent (flag I rejected).
  sub_pols <- c("ESP-1800-2025", "FRA-1919-2025", "ITA-1947-2025")
  out_mtf <- testthat::with_mocked_bindings(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap[ap$polity_code %in% sub_pols, ],
      base_extension = base[base$polity_code %in% sub_pols, ],
      temporary_grassland = tg_mod[tg_mod$polity_code %in% sub_pols, ],
      items_prod_full = items,
      temp_grassland_basis = "modelled_then_fao"
    ),
    .fetch_fao_rl = function(...) fao_6633,
    .package = "whep"
  )
  testthat::expect_identical(
    out_mtf$temp_grassland_source,
    c("modelled_cbs_3002", "fao_6633_official", "absent")
  )
  testthat::expect_equal(out_mtf$temp_grassland_netted_ha, c(200, 0, 0))
  testthat::expect_equal(
    out_mtf$impact_u + out_mtf$temp_grassland_netted_ha,
    c(1000, 1000, 1000)
  )

  # fao_official uses official 6633 everywhere (ESP 500, FRA 0) and ignores
  # flag "I" on ITA.
  out_fo <- testthat::with_mocked_bindings(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap[ap$polity_code %in% sub_pols, ],
      base_extension = base[base$polity_code %in% sub_pols, ],
      items_prod_full = items,
      temp_grassland_basis = "fao_official"
    ),
    .fetch_fao_rl = function(...) fao_6633,
    .package = "whep"
  )
  testthat::expect_identical(
    out_fo$temp_grassland_source,
    c("fao_6633_official", "fao_6633_official", "absent")
  )
  testthat::expect_equal(out_fo$temp_grassland_netted_ha, c(500, 0, 0))
  testthat::expect_equal(
    out_fo$impact_u + out_fo$temp_grassland_netted_ha,
    c(1000, 1000, 1000)
  )

  # fao_all includes flag "I" on ITA (300) as fao_6633_all.
  out_fa <- testthat::with_mocked_bindings(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap[ap$polity_code %in% sub_pols, ],
      base_extension = base[base$polity_code %in% sub_pols, ],
      items_prod_full = items,
      temp_grassland_basis = "fao_all"
    ),
    .fetch_fao_rl = function(...) fao_6633,
    .package = "whep"
  )
  testthat::expect_identical(
    out_fa$temp_grassland_source,
    rep("fao_6633_all", 3L)
  )
  testthat::expect_equal(out_fa$temp_grassland_netted_ha, c(500, 0, 300))
  testthat::expect_equal(
    out_fa$impact_u + out_fa$temp_grassland_netted_ha,
    c(1000, 1000, 1000)
  )

  # none nets 0 everywhere and tags "not_netted".
  out_none <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap[ap$polity_code %in% sub_pols, ],
    base_extension = base[base$polity_code %in% sub_pols, ],
    temporary_grassland = tg_mod[tg_mod$polity_code %in% sub_pols, ],
    items_prod_full = items,
    temp_grassland_basis = "none"
  )
  testthat::expect_identical(
    out_none$temp_grassland_source,
    rep("not_netted", 3L)
  )
  testthat::expect_equal(out_none$temp_grassland_netted_ha, c(0, 0, 0))
  testthat::expect_equal(out_none$impact_u, c(1000, 1000, 1000))
})

testthat::test_that("unsupported_target obeys conservation and aborts", {
  # .unsupported_targets() on empty base returns typed 0-row data.table.
  u0 <- whep:::.unsupported_targets(
    data.table::data.table(
      year = integer(),
      polity_code = character(),
      item_cbs_code = integer(),
      physical_ha = numeric(),
      kind = character()
    ),
    data.table::data.table(
      polity_code = character(),
      year = integer(),
      arable_ha = numeric(),
      permanent_ha = numeric()
    )
  )
  testthat::expect_identical(nrow(u0), 0L)
  testthat::expect_identical(names(u0), c("polity_code", "year", "kind", "ha"))
  items <- .apli_items()
  # ESP 2020: fully supported (arable + perennial)
  # MHL 2020: perennial only, positive arable_ha (unsupported arable)
  # FRA 2020: arable only, positive permanent_ha (unsupported perennial)
  # ITA 2020: arable + zero-area perennial row, positive permanent_ha
  #           (zero perennial base also counts as unsupported perennial!)
  # TUN 2020: present in ap only, zero crop rows in base (ignored)
  base <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2020L, "ESP-1800-2025", 2511L,          600,
    2020L, "ESP-1800-2025", 2560L,          200,
    2020L, "MHL-1874-2025", 2560L,          300,
    2020L, "FRA-1919-2025", 2511L,          500,
    2020L, "ITA-1947-2025", 2511L,          400,
    2020L, "ITA-1947-2025", 2560L,          0
  )
  ap <- tibble::tribble(
    ~polity_code,    ~year, ~arable_ha, ~permanent_ha,
    "ESP-1800-2025", 2020L, 800,        200,
    "MHL-1874-2025", 2020L, 150,        300,
    "FRA-1919-2025", 2020L, 700,        120,
    "ITA-1947-2025", 2020L, 500,        80,
    "TUN-1881-2025", 2020L, 900,        400
  )

  testthat::expect_warning(
    out_un <- whep::build_fao_arable_fallow_extension(
      arable_permanent = ap,
      base_extension = base,
      temporary_grassland = .apli_empty_tg(),
      items_prod_full = items,
      unsupported_target = "unallocated"
    ),
    "unallocated"
  )
  testthat::expect_warning(
    out_zero <- whep::build_fao_arable_fallow_extension(
      arable_permanent = ap,
      base_extension = base,
      temporary_grassland = .apli_empty_tg(),
      items_prod_full = items,
      unsupported_target = "zero"
    ),
    "zero"
  )
  testthat::expect_warning(
    out_drop <- whep::build_fao_arable_fallow_extension(
      arable_permanent = ap,
      base_extension = base,
      temporary_grassland = .apli_empty_tg(),
      items_prod_full = items,
      unsupported_target = "drop"
    ),
    "drop"
  )

  # TUN (not in base) does not appear in any output.
  testthat::expect_false("TUN-1881-2025" %in% out_un$polity_code)

  # Exact total FAO cropland conservation under "unallocated" for all polities
  # present in base.
  ap_in_base <- ap[ap$polity_code %in% unique(base$polity_code), ]
  testthat::expect_equal(
    sum(out_un$impact_u),
    sum(ap_in_base$arable_ha + ap_in_base$permanent_ha),
    tolerance = 1e-10
  )

  # Removing NA-item rows from "unallocated" reproduces "zero" identically.
  cmp_cols <- c("year", "polity_code", "item_cbs_code", "impact_u")
  testthat::expect_equal(
    dplyr::select(
      dplyr::filter(out_un, !is.na(.data$item_cbs_code)),
      dplyr::all_of(cmp_cols)
    ),
    dplyr::select(out_zero, dplyr::all_of(cmp_cols))
  )

  # "drop" deletes all 3 affected polity-years completely, leaving ESP intact
  # and identical across all 3 treatments.
  testthat::expect_identical(unique(out_drop$polity_code), "ESP-1800-2025")
  testthat::expect_equal(
    dplyr::select(out_drop, dplyr::all_of(cmp_cols)),
    dplyr::select(
      dplyr::filter(out_zero, .data$polity_code == "ESP-1800-2025"),
      dplyr::all_of(cmp_cols)
    )
  )

  # Perennial-only unsupported abort names perennial base area specifically.
  testthat::expect_error(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap[ap$polity_code == "FRA-1919-2025", ],
      base_extension = base[base$polity_code == "FRA-1919-2025", ],
      temporary_grassland = .apli_empty_tg(),
      items_prod_full = items,
      unsupported_target = "abort"
    ),
    "without positive perennial base area"
  )
  # Zero-area perennial row also triggers perennial abort.
  testthat::expect_error(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap[ap$polity_code == "ITA-1947-2025", ],
      base_extension = base[base$polity_code == "ITA-1947-2025", ],
      temporary_grassland = .apli_empty_tg(),
      items_prod_full = items,
      unsupported_target = "abort"
    ),
    "without positive perennial base area"
  )
})

testthat::test_that("fodder gaps conserve totals and enforce hole rules", {
  items <- .apli_items()
  # 2016: pre-start (no fodder); 2017: fodder 2000 & 2003 reported;
  # 2018: interior hole (no fodder); 2019: fodder 2000 & 2003 reported (with
  # 5x jump on 2003 vs 2017); 2020: lapsed.
  base <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2016L, "ESP-1800-2025", 2511L,          800,
    2017L, "ESP-1800-2025", 2000L,          50,
    2017L, "ESP-1800-2025", 2003L,          40,
    2017L, "ESP-1800-2025", 2511L,          800,
    2018L, "ESP-1800-2025", 2511L,          800,
    2019L, "ESP-1800-2025", 2000L,          55,
    2019L, "ESP-1800-2025", 2003L,          200,
    2019L, "ESP-1800-2025", 2511L,          800,
    2020L, "ESP-1800-2025", 2511L,          800
  )
  ap <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2016L:2020L,
    arable_ha = 1200,
    permanent_ha = 0
  )

  for (fg in c("as_reported", "carry_forward", "drop")) {
    out_fg <- suppressWarnings(whep::build_fao_arable_fallow_extension(
      arable_permanent = ap,
      base_extension = base,
      temporary_grassland = .apli_empty_tg(),
      items_prod_full = items,
      fodder_gap = fg
    ))
    tots <- out_fg |>
      dplyr::summarise(s = sum(.data$impact_u), .by = c("polity_code", "year"))
    testthat::expect_equal(tots$s, rep(1200, 5L), tolerance = 1e-10)
  }

  # Legacy carry_forward: never backfills 2016, never interpolates interior
  # hole 2018, carries 2019 forward to 2020.
  out_leg <- suppressWarnings(whep::build_fao_arable_fallow_extension(
    arable_permanent = ap,
    base_extension = base,
    temporary_grassland = .apli_empty_tg(),
    items_prod_full = items,
    fodder_gap = "carry_forward",
    imputation_method = "legacy"
  ))
  fod_yrs_2000 <- sort(unique(out_leg$year[out_leg$item_cbs_code == 2000L]))
  testthat::expect_identical(fod_yrs_2000, c(2017L, 2019L, 2020L))

  # Panel carry_forward with max_jump = 2: fills smooth 2000 interior hole
  # (50 -> 55, ratio 1.1 <= 2), blocks 2003 interior hole (40 -> 200, ratio 5),
  # and never backfills 2016 for either fodder item.
  out_mc <- suppressWarnings(whep::build_fao_arable_fallow_extension(
    arable_permanent = ap,
    base_extension = base,
    temporary_grassland = .apli_empty_tg(),
    items_prod_full = items,
    fodder_gap = "carry_forward",
    imputation_method = "monotone_cubic",
    max_jump = 2
  ))
  testthat::expect_identical(
    sort(unique(out_mc$year[out_mc$item_cbs_code == 2000L])),
    c(2017L, 2018L, 2019L, 2020L)
  )
  testthat::expect_identical(
    sort(unique(out_mc$year[out_mc$item_cbs_code == 2003L])),
    c(2017L, 2019L, 2020L)
  )

  # drop removes all 4 fodder codes (2000:2003); if a polity-year ONLY had
  # fodder and positive arable_ha, drop routes through unsupported_target.
  fod_only_base <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2019L, "ESP-1800-2025", 2001L,          300,
    2019L, "ESP-1800-2025", 2002L,          200,
    2019L, "ESP-1800-2025", 2560L,          100
  )
  fod_only_ap <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2019L,
    arable_ha = 500,
    permanent_ha = 100
  )
  out_drop_fod <- suppressWarnings(whep::build_fao_arable_fallow_extension(
    arable_permanent = fod_only_ap,
    base_extension = fod_only_base,
    temporary_grassland = .apli_empty_tg(),
    items_prod_full = items,
    fodder_gap = "drop",
    unsupported_target = "unallocated"
  ))
  testthat::expect_equal(sum(out_drop_fod$impact_u), 600)
  testthat::expect_equal(
    out_drop_fod$impact_u[is.na(out_drop_fod$item_cbs_code)],
    500
  )

  # carry_forward with no fodder rows at all is a clean no-op.
  no_fod_base <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2019L, "ESP-1800-2025", 2511L,          400,
    2020L, "ESP-1800-2025", 2511L,          400
  )
  testthat::expect_no_warning(
    out_nf <- whep::build_fao_arable_fallow_extension(
      arable_permanent = ap[ap$year %in% c(2019L, 2020L), ],
      base_extension = no_fod_base,
      temporary_grassland = .apli_empty_tg(),
      items_prod_full = items,
      fodder_gap = "carry_forward"
    )
  )
  testthat::expect_equal(out_nf$impact_u, c(1200, 1200))

  # Fodder-share warning boundary: exact 0.5 stays silent; 0.501 warns.
  base_half <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2019L, "ESP-1800-2025", 2003L,          500,
    2019L, "ESP-1800-2025", 2511L,          500
  )
  ap_one <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2019L,
    arable_ha = 1000,
    permanent_ha = 0
  )
  testthat::expect_no_warning(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap_one,
      base_extension = base_half,
      temporary_grassland = .apli_empty_tg(),
      items_prod_full = items
    )
  )
  base_over <- dplyr::mutate(
    base_half,
    impact_u = c(501, 499)
  )
  testthat::expect_warning(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap_one,
      base_extension = base_over,
      temporary_grassland = .apli_empty_tg(),
      items_prod_full = items
    ),
    "Fodder crops take over half"
  )
  # Multi-year 2019/2020 seam: both netting and fodder stop in 2020 under
  # defaults, detected by check_arable_composition(); modelled_then_fao +
  # carry_forward resolves both breaks while conserving FAO arable each year.
  seam_base <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2016L, "ESP-1800-2025", 2003L,          90,
    2016L, "ESP-1800-2025", 2511L,          600,
    2016L, "ESP-1800-2025", 2560L,          200,
    2017L, "ESP-1800-2025", 2003L,          95,
    2017L, "ESP-1800-2025", 2511L,          600,
    2017L, "ESP-1800-2025", 2560L,          200,
    2018L, "ESP-1800-2025", 2003L,          100,
    2018L, "ESP-1800-2025", 2511L,          600,
    2018L, "ESP-1800-2025", 2560L,          200,
    2019L, "ESP-1800-2025", 2003L,          105,
    2019L, "ESP-1800-2025", 2511L,          600,
    2019L, "ESP-1800-2025", 2560L,          200,
    2020L, "ESP-1800-2025", 2511L,          600,
    2020L, "ESP-1800-2025", 2560L,          200
  )
  seam_ap <- tibble::tribble(
    ~polity_code,    ~year, ~arable_ha, ~permanent_ha,
    "ESP-1800-2025", 2016L, 1000,       300,
    "ESP-1800-2025", 2017L, 1000,       300,
    "ESP-1800-2025", 2018L, 1000,       300,
    "ESP-1800-2025", 2019L, 1000,       300,
    "ESP-1800-2025", 2020L, 1000,       300
  )
  seam_tg <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs_code, ~impact_u,
    "ESP-1800-2025", 2016L, 3002L,          150,
    "ESP-1800-2025", 2017L, 3002L,          150,
    "ESP-1800-2025", 2018L, 3002L,          150,
    "ESP-1800-2025", 2019L, 3002L,          150
  )
  seam_fao6633 <- tibble::tribble(
    ~"Area Code", ~"Item Code", ~Element, ~Unit,     ~Year, ~Value, ~Flag,
    203L,         6633L,        "Area",   "1000 ha", 2020L, 0.15,   "A"
  )
  seam_def <- suppressWarnings(whep::build_fao_arable_fallow_extension(
    arable_permanent = seam_ap,
    base_extension = seam_base,
    temporary_grassland = seam_tg,
    items_prod_full = items
  ))
  seam_comp_def <- whep::check_arable_composition(
    seam_def,
    items_prod_full = items
  )
  testthat::expect_true(all(seam_comp_def$broken))
  testthat::expect_identical(seam_comp_def$break_year, c(2020L, 2020L))

  seam_fix <- testthat::with_mocked_bindings(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = seam_ap,
      base_extension = seam_base,
      temporary_grassland = seam_tg,
      items_prod_full = items,
      temp_grassland_basis = "modelled_then_fao",
      fodder_gap = "carry_forward",
      imputation_method = "kalman_llt",
      include_uncertainty = TRUE
    ),
    .fetch_fao_rl = function(...) seam_fao6633,
    .package = "whep"
  )
  seam_comp_fix <- whep::check_arable_composition(
    seam_fix,
    items_prod_full = items
  )
  testthat::expect_true(all(!seam_comp_fix$broken))

  # Exact 90% log-scale interval formula on kalman_llt uncertainty columns.
  z95 <- stats::qnorm(0.95)
  ok_u <- is.finite(seam_fix$value_sd_log)
  testthat::expect_true(all(ok_u))
  testthat::expect_equal(
    seam_fix$value_lower[ok_u],
    seam_fix$impact_u[ok_u] * exp(-z95 * seam_fix$value_sd_log[ok_u]),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    seam_fix$value_upper[ok_u],
    seam_fix$impact_u[ok_u] * exp(z95 * seam_fix$value_sd_log[ok_u]),
    tolerance = 1e-12
  )

  # .fodder_coverage() on empty base returns typed 0-row data.table.
  fc0 <- whep:::.fodder_coverage(data.table::data.table(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    physical_ha = numeric(),
    kind = character()
  ))
  testthat::expect_identical(nrow(fc0), 0L)
  testthat::expect_identical(
    names(fc0),
    c("polity_code", "year", "fodder_coverage")
  )
})

testthat::test_that("extension validates columns, args, and NA keys", {
  items <- .apli_items()
  base <- tibble::tibble(
    year = 2020L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    impact_u = 400
  )
  ap <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2020L,
    arable_ha = 600,
    permanent_ha = 0
  )
  tg <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2020L,
    item_cbs_code = 3002L,
    impact_u = 50
  )
  wt <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    weight = 1
  )

  # Missing required columns abort cleanly for each table.
  for (col in c("year", "item_cbs_code", "impact_u")) {
    testthat::expect_error(
      whep::build_fao_arable_fallow_extension(
        arable_permanent = ap,
        base_extension = dplyr::select(base, -dplyr::all_of(col)),
        temporary_grassland = tg,
        items_prod_full = items
      ),
      col
    )
  }
  for (col in c("year", "arable_ha", "permanent_ha")) {
    testthat::expect_error(
      whep::build_fao_arable_fallow_extension(
        arable_permanent = dplyr::select(ap, -dplyr::all_of(col)),
        base_extension = base,
        temporary_grassland = tg,
        items_prod_full = items
      ),
      col
    )
  }
  for (col in c("year", "item_cbs_code", "impact_u")) {
    testthat::expect_error(
      whep::build_fao_arable_fallow_extension(
        arable_permanent = ap,
        base_extension = base,
        temporary_grassland = dplyr::select(tg, -dplyr::all_of(col)),
        items_prod_full = items
      ),
      col
    )
  }
  for (col in c("item_cbs_code", "weight")) {
    testthat::expect_error(
      whep::build_fao_arable_fallow_extension(
        arable_permanent = ap,
        base_extension = base,
        fallow_weights = dplyr::select(wt, -dplyr::all_of(col)),
        temporary_grassland = tg,
        items_prod_full = items
      ),
      col
    )
  }

  # Invalid choice arguments abort with rlang_error.
  testthat::expect_error(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap,
      base_extension = base,
      temporary_grassland = tg,
      temp_grassland_basis = "invalid"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap,
      base_extension = base,
      temporary_grassland = tg,
      fodder_gap = "invalid"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap,
      base_extension = base,
      temporary_grassland = tg,
      unsupported_target = "invalid"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap,
      base_extension = base,
      temporary_grassland = tg,
      imputation_method = "ssm_proxy"
    ),
    class = "rlang_error"
  )

  # All-NA polity_code in non-empty base_extension aborts with
  # whep_missing_polity_key, while mixed valid + NA drops only the NA row.
  na_base <- dplyr::mutate(base, polity_code = NA_character_)
  testthat::expect_error(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap,
      base_extension = na_base,
      temporary_grassland = tg,
      items_prod_full = items
    ),
    class = "whep_missing_polity_key"
  )
  mix_base <- dplyr::bind_rows(base, na_base)
  out_mix <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap,
    base_extension = mix_base,
    temporary_grassland = tg,
    items_prod_full = items
  )
  testthat::expect_identical(nrow(out_mix), 1L)
  testthat::expect_equal(out_mix$impact_u, 550)
})

# 4. Diagnostic invariants: fodder share & arable composition -----------------

testthat::test_that("check_fodder_land_share obeys bounds and scaling", {
  items <- .apli_items()
  ext <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2020L, "ESP-1800-2025", 2000L,          100,
    2020L, "ESP-1800-2025", 2001L,          150,
    2020L, "ESP-1800-2025", 2511L,          250,
    2020L, "ESP-1800-2025", 2560L,          900,
    2020L, "ESP-1800-2025", NA_integer_,    500,
    2020L, "FRA-1919-2025", 2002L,          300,
    2020L, "FRA-1919-2025", 2003L,          300,
    2020L, "FRA-1919-2025", 2511L,          400,
    2020L, "ITA-1947-2025", 3002L,          800,
    2020L, "ITA-1947-2025", 2511L,          200,
    2020L, "PRT-1800-2025", 2511L,          0
  )

  sh <- whep::check_fodder_land_share(
    ext,
    threshold = 0.5,
    items_prod_full = items
  )

  # Ordering: FRA (0.6) > ESP (0.5) > ITA (0.0) > PRT (NA last).
  testthat::expect_identical(
    sh$polity_code,
    c("FRA-1919-2025", "ESP-1800-2025", "ITA-1947-2025", "PRT-1800-2025")
  )
  # Bounds & exclusion invariants: perennials (2560) and NA items excluded,
  # CBS 3002 is NOT counted in fodder_ha.
  non_na <- sh[!is.na(sh$fodder_share), ]
  testthat::expect_true(all(non_na$fodder_ha >= 0))
  testthat::expect_true(all(non_na$fodder_ha <= non_na$arable_ha))
  testthat::expect_true(all(
    non_na$fodder_share >= 0 & non_na$fodder_share <= 1
  ))
  testthat::expect_equal(sh$fodder_share[1:3], c(0.6, 0.5, 0.0))
  testthat::expect_true(is.na(sh$fodder_share[[4L]]))
  # Strict inequality: 0.5 is NOT flagged at threshold = 0.5; 0.6 IS flagged.
  testthat::expect_identical(sh$flagged, c(TRUE, FALSE, FALSE, FALSE))

  # Integer scalar threshold (0L) works cleanly.
  sh_int <- whep::check_fodder_land_share(
    ext,
    threshold = 0L,
    items_prod_full = items
  )
  testthat::expect_identical(sh_int$flagged, c(TRUE, TRUE, FALSE, FALSE))

  # Scale invariance: multiplying impact_u by 5.5 keeps shares & flags equal.
  sh_scaled <- whep::check_fodder_land_share(
    dplyr::mutate(ext, impact_u = .data$impact_u * 5.5),
    threshold = 0.5,
    items_prod_full = items
  )
  testthat::expect_equal(sh_scaled$fodder_ha, sh$fodder_ha * 5.5)
  testthat::expect_equal(sh_scaled$arable_ha, sh$arable_ha * 5.5)
  testthat::expect_equal(sh_scaled$fodder_share, sh$fodder_share)
  testthat::expect_identical(sh_scaled$flagged, sh$flagged)

  # Transitional area_code parity with native polity_code.
  ext_leg <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2020L, 10L,        2003L,          600,
    2020L, 10L,        2511L,          400
  )
  ext_pol <- dplyr::mutate(
    dplyr::select(ext_leg, -"area_code"),
    polity_code = "AUS-1901-2025"
  )
  testthat::expect_identical(
    whep::check_fodder_land_share(ext_leg, items_prod_full = items),
    whep::check_fodder_land_share(ext_pol, items_prod_full = items)
  )

  # Empty and all-NA polity inputs return typed 0-row tibbles.
  empty_ext <- ext[0L, ]
  sh_0 <- whep::check_fodder_land_share(empty_ext, items_prod_full = items)
  testthat::expect_identical(nrow(sh_0), 0L)
  testthat::expect_identical(
    names(sh_0),
    c(
      "year",
      "polity_code",
      "fodder_ha",
      "arable_ha",
      "fodder_share",
      "flagged"
    )
  )

  # Error contracts: missing columns, missing territorial key, bad threshold.
  for (col in c("year", "item_cbs_code", "impact_u")) {
    testthat::expect_error(
      whep::check_fodder_land_share(
        dplyr::select(ext, -dplyr::all_of(col)),
        items_prod_full = items
      ),
      col
    )
  }
  testthat::expect_error(
    whep::check_fodder_land_share(
      dplyr::select(ext, -"polity_code"),
      items_prod_full = items
    ),
    class = "whep_missing_polity_key"
  )
  for (bad_thr in list(c(0.2, 0.5), "0.5", NULL, TRUE)) {
    testthat::expect_error(
      whep::check_fodder_land_share(ext, threshold = bad_thr),
      "single number"
    )
  }
})

testthat::test_that("check_arable_composition obeys counting invariants", {
  items <- .apli_items()
  # Seven distinct panel topologies in one call:
  # AUS: continuous presence across 2018-2020 (both terms)
  # ESP: interior gap in 2019 then recovery in 2020 (fodder); unbroken netting
  # FRA: late onset (fodder starts 2019); netting stops mid-panel (2019)
  # ITA: sparse years 2010, 2015, 2020; fodder stops 2015 -> break_year 2020
  # PRT: never present for fodder, "not_netted" for netting
  # TUN: single-year panel (2020) with fodder present & netting absent
  # BWA: single-year panel (2020) with neither term + unallocated NA row
  ext <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u, ~src,               ~ha,
    2018L, "AUS-1901-2025", 2003L,          100,       "modelled_cbs_3002", 50,
    2018L, "AUS-1901-2025", 2511L,          900,       "modelled_cbs_3002", 50,
    2019L, "AUS-1901-2025", 2003L,          100,       "modelled_cbs_3002", 50,
    2019L, "AUS-1901-2025", 2511L,          900,       "modelled_cbs_3002", 50,
    2020L, "AUS-1901-2025", 2003L,          100,       "fao_6633_official", 0,
    2020L, "AUS-1901-2025", 2511L,          900,       "fao_6633_official", 0,
    2018L, "ESP-1800-2025", 2003L,          100,       "fao_6633_official", 0,
    2018L, "ESP-1800-2025", 2511L,          900,       "fao_6633_official", 0,
    2019L, "ESP-1800-2025", 2511L,          1000,      "fao_6633_official", 0,
    2020L, "ESP-1800-2025", 2003L,          100,       "fao_6633_official", 0,
    2020L, "ESP-1800-2025", 2511L,          900,       "fao_6633_official", 0,
    2018L, "FRA-1919-2025", 2511L,          1000,      "modelled_cbs_3002", 80,
    2019L, "FRA-1919-2025", 2003L,          100,       "absent",            0,
    2019L, "FRA-1919-2025", 2511L,          900,       "absent",            0,
    2020L, "FRA-1919-2025", 2003L,          100,       "absent",            0,
    2020L, "FRA-1919-2025", 2511L,          900,       "absent",            0,
    2010L, "ITA-1947-2025", 2003L,          100,       "modelled_cbs_3002", 40,
    2010L, "ITA-1947-2025", 2511L,          900,       "modelled_cbs_3002", 40,
    2015L, "ITA-1947-2025", 2003L,          100,       "absent",            0,
    2015L, "ITA-1947-2025", 2511L,          900,       "absent",            0,
    2020L, "ITA-1947-2025", 2511L,          1000,      "absent",            0,
    2018L, "PRT-1800-2025", 2511L,          500,       "not_netted",        0,
    2019L, "PRT-1800-2025", 2511L,          500,       "not_netted",        0,
    2020L, "TUN-1881-2025", 2003L,          200,       "absent",            0,
    2020L, "TUN-1881-2025", 2511L,          800,       "absent",            0,
    2020L, "BWA-1966-2025", 2511L,          400,       "absent",            0,
    2021L, "BWA-1966-2025", NA_integer_,    100,       "absent",            0
  ) |>
    dplyr::rename(
      temp_grassland_source = "src",
      temp_grassland_netted_ha = "ha"
    )

  comp <- whep::check_arable_composition(ext, items_prod_full = items)

  # Universal structural invariants across every returned row.
  panel_yrs <- ext |>
    dplyr::filter(!is.na(.data$item_cbs_code)) |>
    dplyr::distinct(.data$polity_code, .data$year)
  panel_cnt <- panel_yrs |>
    dplyr::summarise(panel_n = dplyr::n(), .by = "polity_code")
  chk <- dplyr::left_join(comp, panel_cnt, by = "polity_code")

  testthat::expect_true(all(chk$panel_first_year <= chk$panel_last_year))
  testthat::expect_true(all(
    chk$n_years_absent >= 0L & chk$n_years_absent <= chk$panel_n
  ))
  # never_present implies NA term bounds, NA break_year, !broken, all absent.
  np <- chk[chk$never_present, ]
  testthat::expect_true(all(is.na(np$term_first_year)))
  testthat::expect_true(all(is.na(np$term_last_year)))
  testthat::expect_true(all(is.na(np$break_year)))
  testthat::expect_true(all(!np$broken))
  testthat::expect_identical(np$n_years_absent, np$panel_n)
  # present rows satisfy panel_first <= term_first <= term_last <= panel_last.
  pr <- chk[!chk$never_present, ]
  testthat::expect_true(all(pr$panel_first_year <= pr$term_first_year))
  testthat::expect_true(all(pr$term_first_year <= pr$term_last_year))
  testthat::expect_true(all(pr$term_last_year <= pr$panel_last_year))
  testthat::expect_true(all(pr$n_years_absent < pr$panel_n))
  # broken rows have break_year strictly after term_last_year AND actually on
  # that polity's panel; unbroken rows have NA break_year.
  br <- chk[chk$broken, ]
  unbr <- chk[!chk$broken, ]
  testthat::expect_true(all(
    br$break_year > br$term_last_year & br$break_year <= br$panel_last_year
  ))
  testthat::expect_true(all(is.na(unbr$break_year)))
  for (i in seq_len(nrow(br))) {
    yrs_i <- panel_yrs$year[panel_yrs$polity_code == br$polity_code[[i]]]
    testthat::expect_true(br$break_year[[i]] %in% yrs_i)
  }

  # Spot-check topology-specific outcomes.
  row_of <- function(p, t) {
    comp[comp$polity_code == p & comp$term == t, ]
  }
  testthat::expect_false(
    row_of("AUS-1901-2025", "temp_grassland_netting")$broken
  )
  testthat::expect_identical(
    row_of("ESP-1800-2025", "fodder")$n_years_absent,
    1L
  )
  testthat::expect_false(row_of("ESP-1800-2025", "fodder")$broken)
  testthat::expect_identical(
    row_of("FRA-1919-2025", "fodder")$term_first_year,
    2019L
  )
  testthat::expect_false(row_of("FRA-1919-2025", "fodder")$broken)
  testthat::expect_identical(
    row_of("FRA-1919-2025", "temp_grassland_netting")$break_year,
    2019L
  )
  testthat::expect_identical(
    row_of("ITA-1947-2025", "fodder")$break_year,
    2020L
  )
  testthat::expect_identical(
    row_of("ITA-1947-2025", "temp_grassland_netting")$break_year,
    2015L
  )
  testthat::expect_true(
    row_of("PRT-1800-2025", "temp_grassland_netting")$never_present
  )
  # Unallocated NA row in BWA 2021 did NOT extend BWA's panel_last_year.
  testthat::expect_identical(
    row_of("BWA-1966-2025", "fodder")$panel_last_year,
    2020L
  )

  # Without temp_grassland_source, netting coverage falls back to netted_ha > 0:
  # AUS 2020 (netted_ha == 0) flips to broken at 2020.
  comp_num <- whep::check_arable_composition(
    dplyr::select(ext, -"temp_grassland_source"),
    items_prod_full = items
  )
  aus_tg_num <- comp_num[
    comp_num$polity_code == "AUS-1901-2025" &
      comp_num$term == "temp_grassland_netting",
  ]
  testthat::expect_true(aus_tg_num$broken)
  testthat::expect_identical(aus_tg_num$break_year, 2020L)

  # .term_coverage() direct empty-panel guard returns prototype cleanly.
  tc_0 <- whep:::.term_coverage(
    data.table::data.table(year = integer(), polity_code = character()),
    data.table::data.table(
      year = integer(),
      polity_code = character(),
      term_ha = numeric()
    ),
    "fodder"
  )
  testthat::expect_identical(tc_0, whep:::.arable_composition_proto())

  # Transitional area_code parity and missing-column/key aborts.
  ext_leg <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2019L, 10L,        2003L,          100,
    2019L, 10L,        2511L,          900,
    2020L, 10L,        2511L,          1000
  )
  ext_pol <- dplyr::mutate(
    dplyr::select(ext_leg, -"area_code"),
    polity_code = "AUS-1901-2025"
  )
  testthat::expect_identical(
    whep::check_arable_composition(ext_leg, items_prod_full = items),
    whep::check_arable_composition(ext_pol, items_prod_full = items)
  )
  for (col in c("year", "item_cbs_code", "impact_u")) {
    testthat::expect_error(
      whep::check_arable_composition(
        dplyr::select(ext, -dplyr::all_of(col)),
        items_prod_full = items
      ),
      col
    )
  }
  testthat::expect_error(
    whep::check_arable_composition(
      dplyr::select(ext, -"polity_code"),
      items_prod_full = items
    ),
    class = "whep_missing_polity_key"
  )
})
