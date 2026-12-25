# The FAOSTAT RL vocabulary guard (whep#1034). `element == "Area"` and the
# "1000 ha" unit label are whole-table filters: if either moves, every row
# goes and the land base becomes "no cropland anywhere" rather than an error.

.rl_raw_fixture <- function() {
  tibble::tribble(
    ~"Area Code", ~"Item Code", ~"Element", ~"Unit", ~"Year", ~"Value",
    10L,          6620L,        "Area",     "1000 ha", 2010L,  1000,
    10L,          6621L,        "Area",     "1000 ha", 2010L,  700,
    10L,          6650L,        "Area",     "1000 ha", 2010L,  300
  )
}

testthat::test_that("the FAO land identity holds on a vacuous read", {
  # The identity this reader enforces -- cropland = arable + permanent -- is
  # satisfied perfectly by a table with no rows, which is what a moved label
  # produces. That is the state the guard has to catch instead.
  empty <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    item_code = integer(),
    ha = numeric()
  )
  wide <- whep:::.fao_rl_to_wide(empty)

  expect_supplied_guard(
    identity = all(
      wide$cropland_ha == wide$arable_ha + wide$permanent_ha
    ),
    guard = whep::get_arable_permanent_land(
      years = 2010L,
      data = dplyr::mutate(.rl_raw_fixture(), Element = "Area harvested")
    )
  )
})

testthat::test_that("a boolean Unit column is refused, not filtered away", {
  # whep#1025: the sibling faostat-cbs-new pin shipped every one of its
  # 58,107 Unit values as the boolean TRUE. The same corruption here removes
  # every land row.
  corrupted <- dplyr::mutate(.rl_raw_fixture(), Unit = TRUE)

  testthat::expect_error(
    whep::get_arable_permanent_land(years = 2010L, data = corrupted),
    class = "whep_absent_label"
  )
})

testthat::test_that("the refusal names the label the pin now carries", {
  renamed <- dplyr::mutate(
    .rl_raw_fixture(),
    Element = "Area under cultivation"
  )

  testthat::expect_error(
    whep::get_arable_permanent_land(years = 2010L, data = renamed),
    "Area under cultivation"
  )
})

testthat::test_that("the accepted unit spellings all still read", {
  # "1000 ha", "1000 Ha" and "1000ha" are one label, and folding them is what
  # lets the guard above assert a single spelling.
  spellings <- c("1000 ha", "1000 Ha", "1000ha")
  totals <- purrr::map_dbl(spellings, function(unit) {
    raw <- dplyr::mutate(.rl_raw_fixture(), Unit = unit)
    sum(whep::get_arable_permanent_land(years = 2010L, data = raw)$cropland_ha)
  })

  testthat::expect_equal(totals, rep(1e6, length(spellings)))
})

testthat::test_that("an intact table is read unchanged", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::get_arable_permanent_land(
    years = 2010L,
    data = .rl_raw_fixture()
  )

  pointblank::expect_col_exists(
    out,
    c("polity_code", "year", "arable_ha", "permanent_ha", "cropland_ha")
  )
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_equal(out$cropland_ha, 1e6)
  testthat::expect_equal(out$arable_ha, 7e5)
  testthat::expect_equal(out$permanent_ha, 3e5)
})

testthat::test_that("a logical Note in the landuse pin does not move the result", {
  # whep#1178: the registered faostat-landuse pin carries `Note` as an all-NA
  # logical (readr's type guess on an empty column). The reader never selects
  # it; the result must not depend on which type it has.
  read <- function(note) {
    whep::get_arable_permanent_land(
      years = 2010L,
      data = dplyr::mutate(.rl_raw_fixture(), Note = note)
    )
  }

  testthat::expect_identical(read(NA), read(NA_character_))
  testthat::expect_equal(nrow(read(NA)), 1L)
})

# --- The 2020 fodder break is announced in the output (whep#938) -------------

# Country 10 reports fodder mix to 2019 and none after, the shape the FAOSTAT
# fodder items take in the real panel. Country 20 never reports fodder, and
# country 127 (Marshall Islands) has only a perennial, so no arable base row.
.fodder_break_base <- function() {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2018L, 10L,        2003L,          100,
    2018L, 10L,        2511L,          900,
    2019L, 10L,        2003L,          100,
    2019L, 10L,        2511L,          900,
    2020L, 10L,        2511L,          900,
    2021L, 10L,        2511L,          900,
    2020L, 20L,        2511L,          500,
    2020L, 127L,       2560L,          50
  )
}

.fodder_break_arable <- function() {
  tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    10L,        2018L, 1200,       0,
    10L,        2019L, 1200,       0,
    10L,        2020L, 1200,       0,
    10L,        2021L, 1200,       0,
    20L,        2020L, 600,        0,
    127L,       2020L, 0,          50
  )
}

.fodder_break_items <- function() {
  tibble::tribble(
    ~item_cbs_code, ~Herb_Woody,
    2003L,          "Herbaceous", # fodder mix
    2511L,          "Herbaceous", # wheat
    2560L,          "Woody" # coconuts, perennial
  )
}

.fodder_break_extension <- function(...) {
  suppressWarnings(whep::build_fao_arable_fallow_extension(
    base_extension = .fodder_break_base(),
    arable_permanent = .fodder_break_arable(),
    temporary_grassland = tibble::tibble(
      area_code = integer(),
      year = integer(),
      item_cbs_code = integer(),
      impact_u = numeric()
    ),
    items_prod_full = .fodder_break_items(),
    ...
  ))
}

.coverage_by_year <- function(res, polity) {
  res |>
    dplyr::filter(polity_code == polity) |>
    dplyr::distinct(year, fodder_coverage) |>
    dplyr::arrange(year)
}

testthat::test_that("fodder_coverage marks the years after fodder stops", {
  testthat::skip_if_not_installed("pointblank")
  res <- .fodder_break_extension()

  pointblank::expect_col_vals_in_set(
    res,
    fodder_coverage,
    c("reported", "lapsed", "not_reported")
  )
  pointblank::expect_col_vals_not_null(res, fodder_coverage)
  testthat::expect_equal(
    .coverage_by_year(res, "AUS-1901-2025")$fodder_coverage,
    c("reported", "reported", "lapsed", "lapsed")
  )
  # One label per polity-year: every row of a polity-year agrees.
  testthat::expect_equal(
    nrow(dplyr::distinct(res, polity_code, year, fodder_coverage)),
    nrow(dplyr::distinct(res, polity_code, year))
  )
  testthat::expect_equal(
    .coverage_by_year(res, "BWA-1966-2025")$fodder_coverage,
    "not_reported"
  )
  # A perennial-only polity-year has no fodder input either.
  testthat::expect_equal(
    .coverage_by_year(res, "MHL-1874-2025")$fodder_coverage,
    "not_reported"
  )
})

testthat::test_that("fodder_coverage describes the input, not the treatment", {
  # carry_forward fills 2020-2021 with fodder, but the label still says the
  # input had none there, so a filled year cannot pass for a reported one.
  carried <- .fodder_break_extension(fodder_gap = "carry_forward")
  testthat::expect_true(any(
    carried$item_cbs_code == 2003L & carried$year == 2021L
  ))
  testthat::expect_equal(
    .coverage_by_year(carried, "AUS-1901-2025")$fodder_coverage,
    c("reported", "reported", "lapsed", "lapsed")
  )
  dropped <- .fodder_break_extension(fodder_gap = "drop")
  testthat::expect_false(any(dropped$item_cbs_code == 2003L))
  testthat::expect_equal(
    .coverage_by_year(dropped, "AUS-1901-2025")$fodder_coverage,
    c("reported", "reported", "lapsed", "lapsed")
  )
})

testthat::test_that("the default leaves the reconciled numbers unchanged", {
  res <- .fodder_break_extension()
  # 2020: fodder gone, wheat alone reconciles to the whole 1200 ha -- the
  # break itself, which this PR announces and does not move.
  wheat <- res |>
    dplyr::filter(polity_code == "AUS-1901-2025", item_cbs_code == 2511L)
  testthat::expect_equal(wheat$impact_u, c(1080, 1080, 1200, 1200))
})

testthat::test_that("check_series_jumps sees the fodder break with dropouts", {
  res <- .fodder_break_extension() |>
    dplyr::filter(!is.na(item_cbs_code))
  quiet <- whep::check_series_jumps(
    res,
    impact_u,
    .by = c("polity_code", "item_cbs_code"),
    verbose = FALSE
  )
  testthat::expect_equal(nrow(quiet), 0L)

  flags <- whep::check_series_jumps(
    res,
    impact_u,
    .by = c("polity_code", "item_cbs_code"),
    dropouts = "polity_code",
    verbose = FALSE
  )
  # Only the fodder series: polities 20 and 30 end with the panel of their
  # own, which is not a composition change.
  testthat::expect_equal(flags$polity_code, "AUS-1901-2025")
  testthat::expect_equal(flags$item_cbs_code, 2003L)
  testthat::expect_identical(flags$year, 2020L)
  testthat::expect_equal(flags$ratio, 0)
})

# --- The LUH2 state-label guard (whep#1034) ----------------------------------

# One country, Spain (ISO3 ESP), with LUH2 states before and at the 1961
# splice. `perennial` moves from 20% to 30% of cropland, so a backcast that
# loses it is visibly different from one that keeps it.
.luh2_state_fixture <- function(perennial = c("c3per", "c4per")) {
  tibble::tribble(
    ~ISO3, ~Year, ~Land_Use, ~Area_Mha,
    "ESP", 1950L, "c3ann",   8,
    "ESP", 1950L, "c3per",   1,
    "ESP", 1950L, "c4per",   1,
    "ESP", 1961L, "c3ann",   7,
    "ESP", 1961L, "c3per",   2,
    "ESP", 1961L, "c4per",   1,
    "ESP", 1950L, "pastr",   5,
    "ESP", 1961L, "pastr",   6
  ) |>
    dplyr::mutate(
      Land_Use = dplyr::case_match(
        Land_Use,
        "c3per" ~ perennial[[1L]],
        "c4per" ~ perennial[[2L]],
        .default = Land_Use
      )
    )
}

.luh2_fao_anchor <- function() {
  tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 1961L,
    arable_ha = 6e6,
    permanent_ha = 4e6,
    cropland_ha = 1e7
  )
}

testthat::test_that("a renamed perennial state is refused, not zeroed", {
  # Recase the two perennial states. Without the guard they fall out of the
  # filter, perennial area becomes 0, and the backcast still tiles cropland
  # exactly -- it just carries the FAO 1961 share back unchanged.
  renamed <- .luh2_state_fixture(c("C3PER", "C4PER"))
  vacuous <- testthat::with_mocked_bindings(
    whep:::.luh2_perennial_backcast(
      .luh2_fao_anchor(),
      luh2_data = renamed
    ),
    .luh2_check_states = function(dt, ...) invisible(dt),
    .package = "whep"
  )

  expect_supplied_guard(
    identity = nrow(vacuous) > 0L &&
      isTRUE(all.equal(
        vacuous$cropland_ha,
        vacuous$arable_ha + vacuous$permanent_ha
      )),
    guard = whep:::.luh2_perennial_backcast(
      .luh2_fao_anchor(),
      luh2_data = renamed
    ),
    class = "whep_absent_label"
  )
})

testthat::test_that("the refusal names the state labels the table carries", {
  testthat::expect_error(
    whep:::.read_luh2_cft(.luh2_state_fixture(c("C3PER", "C4PER"))),
    "C3PER"
  )
})

testthat::test_that("a table with no crop state at all is refused", {
  only_pasture <- dplyr::filter(.luh2_state_fixture(), Land_Use == "pastr")
  testthat::expect_error(
    whep:::.read_luh2_cft(only_pasture),
    class = "whep_absent_label"
  )
})

testthat::test_that("a supplied table may lack perennial cropland", {
  # A fixture, or a caller's subset, can legitimately carry no perennial
  # state; every label it does carry is a LUH2 state, so nothing moved.
  annual_only <- dplyr::filter(
    .luh2_state_fixture(),
    !Land_Use %in% c("c3per", "c4per")
  )
  cft <- whep:::.read_luh2_cft(annual_only)
  testthat::expect_equal(cft$perennial, c(0, 0))
  testthat::expect_equal(cft$annual, c(8e6, 7e6))
})

testthat::test_that("the luh2-areas pin must carry every requested state", {
  # The pin is global: perennial cropland exists in the world, so a pin read
  # without c3per/c4per is a truncated pin, not a perennial-free one.
  annual_only <- dplyr::filter(
    .luh2_state_fixture(),
    !Land_Use %in% c("c3per", "c4per")
  )
  testthat::local_mocked_bindings(
    .read_input = function(...) annual_only,
    .package = "whep"
  )
  testthat::expect_error(
    whep:::.read_luh2_cft(),
    class = "whep_absent_label"
  )
})

testthat::test_that("an intact LUH2 table backcasts the perennial share", {
  out <- whep:::.luh2_perennial_backcast(
    .luh2_fao_anchor(),
    luh2_data = .luh2_state_fixture()
  )
  # LUH2 perennial share 0.2 in 1950 vs 0.3 in 1961, spliced on FAO's 0.4.
  testthat::expect_equal(out$permanent_ha / out$cropland_ha, 0.4 * 0.2 / 0.3)
  testthat::expect_equal(out$cropland_ha, 1e7 * 10 / 10)
})

testthat::test_that("a renamed grassland state is refused, not emptied", {
  renamed <- dplyr::mutate(
    .luh2_state_fixture(),
    Land_Use = dplyr::if_else(Land_Use == "pastr", "Pasture", Land_Use)
  )
  testthat::expect_error(
    whep:::.luh2_national_states(c("pastr", "range"), luh2_data = renamed),
    class = "whep_absent_label"
  )
  testthat::expect_equal(
    whep:::.luh2_national_states(
      c("pastr", "range"),
      luh2_data = .luh2_state_fixture()
    )$luh2_ha,
    c(5e6, 6e6)
  )
})


testthat::test_that(".luh2_bridge_iso3c_polity is year-aware and conserves pre-split SSD under un-fold (#680)", {
  skip_if_not_installed("withr")
  withr::local_options(whep.unfold_predecessor_bucket = "all")

  # SDN and SSD both land on SUD-1956-2011 through 2011, then split onto
  # SDN-2011-2025 and SSD-2011-2025 from 2012 onward.
  dated <- data.table::data.table(
    iso3c = c("SDN", "SSD", "SDN", "SSD"),
    year = c(2011L, 2011L, 2012L, 2012L),
    Area_Mha = c(20, 5, 20, 5)
  )
  res <- suppressWarnings(whep:::.luh2_bridge_iso3c_polity(dated))
  res <- res[order(res$year, res$iso3c), ]
  testthat::expect_equal(
    res$polity_code,
    c("SUD-1956-2011", "SUD-1956-2011", "SDN-2011-2025", "SSD-2011-2025")
  )
})

# ---- Native polity_code-only path & parity (Policy 11, whep#1674) -----------

testthat::test_that("get_arable_permanent_land runs natively on polity_code with zero area_code and exact parity", {
  testthat::skip_if_not_installed("pointblank")
  fao_pol <- tibble::tribble(
    ~polity_code,    ~item_code, ~element, ~unit,     ~year, ~value,
    "TUN-1881-2025", 6620L,      "Area",   "1000 ha", 1961L, 4000,
    "TUN-1881-2025", 6621L,      "Area",   "1000 ha", 1961L, 3000,
    "TUN-1881-2025", 6620L,      "Area",   "1000 ha", 2020L, 4950.5,
    "TUN-1881-2025", 6621L,      "Area",   "1000 ha", 2020L, 2831.3,
    "TUN-1881-2025", 6650L,      "Area",   "1000 ha", 2020L, 2119.2
  )
  luh2_pol <- tibble::tribble(
    ~polity_code,    ~year, ~Land_Use, ~Area_Mha,
    "TUN-1881-2025", 1959L, "c3ann",   0.75,
    "TUN-1881-2025", 1959L, "c3per",   0.25,
    "TUN-1881-2025", 1960L, "c3ann",   0.78,
    "TUN-1881-2025", 1960L, "c3per",   0.26,
    "TUN-1881-2025", 1961L, "c3ann",   0.80,
    "TUN-1881-2025", 1961L, "c3per",   0.27
  )
  fao_leg <- tibble::tribble(
    ~"Area Code", ~"Item Code", ~Element, ~Unit,     ~Year, ~Value,
    222L,         6620L,        "Area",   "1000 ha", 1961L, 4000,
    222L,         6621L,        "Area",   "1000 ha", 1961L, 3000,
    222L,         6620L,        "Area",   "1000 ha", 2020L, 4950.5,
    222L,         6621L,        "Area",   "1000 ha", 2020L, 2831.3,
    222L,         6650L,        "Area",   "1000 ha", 2020L, 2119.2
  )
  luh2_leg <- tibble::tribble(
    ~ISO3, ~Year, ~Land_Use, ~Area_Mha,
    "TUN", 1959L, "c3ann",   0.75,
    "TUN", 1959L, "c3per",   0.25,
    "TUN", 1960L, "c3ann",   0.78,
    "TUN", 1960L, "c3per",   0.26,
    "TUN", 1961L, "c3ann",   0.80,
    "TUN", 1961L, "c3per",   0.27
  )

  out_pol <- whep::get_arable_permanent_land(
    years = c(1959L, 1960L, 1961L, 2020L),
    data = fao_pol,
    luh2_data = luh2_pol
  )
  out_leg <- whep::get_arable_permanent_land(
    years = c(1959L, 1960L, 1961L, 2020L),
    data = fao_leg,
    luh2_data = luh2_leg
  )

  testthat::expect_false("area_code" %in% names(out_pol))
  pointblank::expect_col_exists(
    out_pol,
    c(
      "year",
      "polity_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "arable_ha",
      "permanent_ha",
      "cropland_ha",
      "source"
    )
  )
  testthat::expect_equal(
    out_pol$arable_ha + out_pol$permanent_ha,
    out_pol$cropland_ha
  )
  cols <- c(
    "year",
    "polity_code",
    "arable_ha",
    "permanent_ha",
    "cropland_ha",
    "source"
  )
  testthat::expect_equal(
    dplyr::select(out_pol, dplyr::all_of(cols)),
    dplyr::select(out_leg, dplyr::all_of(cols))
  )
})

testthat::test_that("build_fao_arable_fallow_extension and diagnostics run natively on polity_code with zero area_code and exact parity", {
  base_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2019L, "AUS-1901-2025", 2003L,          100,
    2019L, "AUS-1901-2025", 2511L,          900,
    2020L, "AUS-1901-2025", 2511L,          900,
    2020L, "BWA-1966-2025", 2511L,          500,
    2020L, "MHL-1874-2025", 2560L,          50
  )
  ap_pol <- tibble::tribble(
    ~polity_code,    ~year, ~arable_ha, ~permanent_ha,
    "AUS-1901-2025", 2019L, 1200,       0,
    "AUS-1901-2025", 2020L, 1200,       0,
    "BWA-1966-2025", 2020L, 600,        0,
    "MHL-1874-2025", 2020L, 0,          50
  )
  tg_pol <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs_code, ~impact_u,
    "AUS-1901-2025", 2019L, 3002L,          200
  )
  wt_pol <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~weight,
    "AUS-1901-2025", 2511L,          1,
    "AUS-1901-2025", 2003L,          0
  )

  base_leg <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~impact_u,
    2019L, 10L,        2003L,          100,
    2019L, 10L,        2511L,          900,
    2020L, 10L,        2511L,          900,
    2020L, 20L,        2511L,          500,
    2020L, 127L,       2560L,          50
  )
  ap_leg <- tibble::tribble(
    ~area_code, ~year, ~arable_ha, ~permanent_ha,
    10L,        2019L, 1200,       0,
    10L,        2020L, 1200,       0,
    20L,        2020L, 600,        0,
    127L,       2020L, 0,          50
  )
  tg_leg <- tibble::tribble(
    ~area_code, ~year, ~item_cbs_code, ~impact_u,
    10L,        2019L, 3002L,          200
  )
  wt_leg <- tibble::tribble(
    ~area_code, ~item_cbs_code, ~weight,
    10L,        2511L,          1,
    10L,        2003L,          0
  )

  res_pol <- suppressWarnings(whep::build_fao_arable_fallow_extension(
    base_extension = base_pol,
    arable_permanent = ap_pol,
    fallow_weights = wt_pol,
    temporary_grassland = tg_pol,
    items_prod_full = .fodder_break_items()
  ))
  res_leg <- suppressWarnings(whep::build_fao_arable_fallow_extension(
    base_extension = base_leg,
    arable_permanent = ap_leg,
    fallow_weights = wt_leg,
    temporary_grassland = tg_leg,
    items_prod_full = .fodder_break_items()
  ))

  testthat::expect_false("area_code" %in% names(res_pol))
  testthat::expect_false("area_code" %in% names(res_leg))
  testthat::expect_true("polity_code" %in% names(res_pol))
  testthat::expect_equal(res_pol, res_leg)

  # Mass-balance invariant: ordinary arable + CBS 3002 == FAO arable.
  aus_2019 <- dplyr::filter(
    res_pol,
    .data$polity_code == "AUS-1901-2025",
    .data$year == 2019L
  )
  testthat::expect_equal(sum(aus_2019$impact_u) + 200, 1200)

  # Diagnostics run natively on polity_code-only output without area_code.
  share_pol <- whep::check_fodder_land_share(
    res_pol,
    items_prod_full = .fodder_break_items()
  )
  testthat::expect_false("area_code" %in% names(share_pol))
  testthat::expect_true("polity_code" %in% names(share_pol))
  testthat::expect_equal(
    share_pol$fodder_share[
      share_pol$polity_code == "AUS-1901-2025" & share_pol$year == 2019L
    ],
    0.1
  )

  comp_pol <- whep::check_arable_composition(
    res_pol,
    items_prod_full = .fodder_break_items()
  )
  testthat::expect_false("area_code" %in% names(comp_pol))
  testthat::expect_true("polity_code" %in% names(comp_pol))
  aus_breaks <- dplyr::filter(comp_pol, .data$polity_code == "AUS-1901-2025")
  testthat::expect_true(all(aus_breaks$broken))
  testthat::expect_equal(unique(aus_breaks$break_year), 2020L)

  # Missing territorial key aborts with whep_missing_polity_key.
  testthat::expect_error(
    whep::build_fao_arable_fallow_extension(
      base_extension = dplyr::select(base_pol, -"polity_code"),
      arable_permanent = ap_pol,
      temporary_grassland = tg_pol,
      items_prod_full = .fodder_break_items()
    ),
    class = "whep_missing_polity_key"
  )
})

# Bounded gapfilling and panel-model options -----------------------------------

.apl_multi_year_fao <- function(shock_1961 = 1.0) {
  yrs <- 1961L:1966L
  pols <- c(
    "ESP-1939-2025",
    "FRA-1871-2025",
    "ITA-1947-2025",
    "PRT-1910-2025"
  )
  bases <- c(10000, 18000, 12000, 3000)
  pfracs <- c(0.25, 0.10, 0.20, 0.30)
  rows <- purrr::map(seq_along(pols), function(i) {
    crop <- bases[[i]] * (1 + 0.01 * (yrs - 1961L))
    if (i == 1L) {
      crop[[1L]] <- crop[[1L]] * shock_1961
    }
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

.apl_multi_year_luh2 <- function() {
  yrs <- 1955L:1966L
  pols <- c(
    "ESP-1939-2025",
    "FRA-1871-2025",
    "ITA-1947-2025",
    "PRT-1910-2025"
  )
  bases <- c(10, 18, 12, 3)
  pfracs <- c(0.25, 0.10, 0.20, 0.30)
  rows <- purrr::map(seq_along(pols), function(i) {
    tot <- bases[[i]] * (1 + 0.01 * (yrs - 1961L))
    per <- tot * pfracs[[i]]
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

testthat::test_that("get_arable_permanent_land legacy defaults match explicit legacy and respect bounds", {
  fao <- .apl_multi_year_fao()
  luh2 <- .apl_multi_year_luh2()

  def_out <- whep::get_arable_permanent_land(
    years = 1955L:1966L,
    data = fao,
    luh2_data = luh2
  )
  exp_leg <- whep::get_arable_permanent_land(
    years = 1955L:1966L,
    data = fao,
    luh2_data = luh2,
    imputation_method = "legacy",
    max_gap = Inf,
    max_jump = Inf,
    breaks = NULL,
    include_uncertainty = FALSE
  )
  testthat::expect_identical(def_out, exp_leg)
  testthat::expect_false("imputation_status" %in% names(def_out))

  # max_gap = 2 bounds pre-1961 backcast to 1959-1960 only.
  b_gap <- whep::get_arable_permanent_land(
    years = 1955L:1966L,
    data = fao,
    luh2_data = luh2,
    max_gap = 2
  )
  pre_yrs <- sort(unique(b_gap$year[b_gap$year < 1961L]))
  testthat::expect_identical(pre_yrs, c(1959L, 1960L))

  # max_gap = 0 blocks all pre-1961 backcasts while keeping FAO rows intact.
  b_zero <- whep::get_arable_permanent_land(
    years = 1955L:1966L,
    data = fao,
    luh2_data = luh2,
    max_gap = 0
  )
  testthat::expect_equal(sum(b_zero$year < 1961L), 0L)
  testthat::expect_equal(
    b_zero$cropland_ha,
    def_out$cropland_ha[def_out$year >= 1961L]
  )

  # breaks = 1958 stops backcast from bridging across 1958.
  b_brk <- whep::get_arable_permanent_land(
    years = 1955L:1966L,
    data = fao,
    luh2_data = luh2,
    breaks = 1958
  )
  testthat::expect_identical(
    sort(unique(b_brk$year[b_brk$year < 1961L])),
    c(1958L, 1959L, 1960L)
  )

  # max_jump blocks extreme LUH2 ratio swings while preserving normal years.
  luh2_jump <- luh2 |>
    dplyr::mutate(
      Area_Mha = dplyr::if_else(
        .data$polity_code == "ESP-1939-2025" & .data$year == 1955L,
        .data$Area_Mha * 6,
        .data$Area_Mha
      )
    )
  b_jmp <- whep::get_arable_permanent_land(
    years = 1955L:1966L,
    data = fao,
    luh2_data = luh2_jump,
    max_jump = 3
  )
  esp_yrs <- b_jmp$year[b_jmp$polity_code == "ESP-1939-2025"]
  testthat::expect_false(1955L %in% esp_yrs)
  testthat::expect_true(1956L %in% esp_yrs)
})

testthat::test_that("get_arable_permanent_land panel methods preserve FAO identity, Policy 8 fidelity, and shock robustness", {
  fao_shock <- .apl_multi_year_fao(shock_1961 = 0.70)
  luh2 <- .apl_multi_year_luh2()

  leg <- whep::get_arable_permanent_land(
    years = 1955L:1966L,
    data = fao_shock,
    luh2_data = luh2,
    imputation_method = "legacy"
  )
  for (m in c("ssm_proxy", "monotone_cubic", "kalman_llt", "ssm_peer")) {
    out <- whep::get_arable_permanent_land(
      years = 1955L:1966L,
      data = fao_shock,
      luh2_data = luh2,
      imputation_method = m,
      include_uncertainty = TRUE
    )
    # Exact additive FAO identity and non-negativity across every row.
    testthat::expect_equal(
      out$arable_ha + out$permanent_ha,
      out$cropland_ha,
      tolerance = 1e-8
    )
    testthat::expect_true(all(out$arable_ha >= 0 & out$permanent_ha >= 0))
    # Policy 8: raw observed FAO rows are 100% untouched.
    obs_m <- dplyr::filter(out, .data$year >= 1961L)
    obs_l <- dplyr::filter(leg, .data$year >= 1961L)
    testthat::expect_equal(obs_m$cropland_ha, obs_l$cropland_ha)
    testthat::expect_equal(obs_m$arable_ha, obs_l$arable_ha)
    testthat::expect_equal(obs_m$permanent_ha, obs_l$permanent_ha)
    testthat::expect_true(all(obs_m$imputation_status == "observed"))
    testthat::expect_true(all(obs_m$value_sd_log == 0))
    # Pre-1961 provenance and uncertainty columns.
    pre_m <- dplyr::filter(out, .data$year < 1961L)
    testthat::expect_true(nrow(pre_m) > 0L)
    testthat::expect_true(all(pre_m$source == paste0("luh2_", m)))
    testthat::expect_true(all(pre_m$imputation_status == "imputed"))
    if (m %in% c("ssm_proxy", "kalman_llt", "ssm_peer")) {
      testthat::expect_true(all(
        is.finite(pre_m$value_sd_log) & pre_m$value_sd_log > 0
      ))
      testthat::expect_true(all(
        pre_m$value_lower < pre_m$cropland_ha &
          pre_m$cropland_ha < pre_m$value_upper
      ))
    }
  }

  # Under -30% 1961 shock on Spain, ssm_proxy robust anchoring beats legacy.
  ssm_out <- whep::get_arable_permanent_land(
    years = 1955L:1966L,
    data = fao_shock,
    luh2_data = luh2,
    imputation_method = "ssm_proxy"
  )
  true_esp_1960 <- 10000 * (1 - 0.01) * 1000
  leg_1960 <- leg$cropland_ha[
    leg$polity_code == "ESP-1939-2025" & leg$year == 1960L
  ]
  ssm_1960 <- ssm_out$cropland_ha[
    ssm_out$polity_code == "ESP-1939-2025" & ssm_out$year == 1960L
  ]
  testthat::expect_lt(
    abs(ssm_1960 - true_esp_1960),
    abs(leg_1960 - true_esp_1960)
  )
})

testthat::test_that("get_arable_permanent_land panel methods fill interior FAO gaps with max_gap and max_jump guards", {
  fao_gap <- tibble::tribble(
    ~polity_code,    ~item_code, ~element, ~unit,     ~year, ~value,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 2010L, 1000,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 2010L, 700,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 2011L, 1020,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 2011L, 714,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 2014L, 1080,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 2014L, 756,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 2015L, 1100,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 2015L, 770
  )

  # Legacy does not manufacture interior post-1961 rows.
  leg <- whep::get_arable_permanent_land(years = 2010L:2015L, data = fao_gap)
  testthat::expect_identical(leg$year, c(2010L, 2011L, 2014L, 2015L))

  # monotone_cubic fills the 2-year interior gap (2012-2013) cleanly.
  mc <- whep::get_arable_permanent_land(
    years = 2010L:2015L,
    data = fao_gap,
    imputation_method = "monotone_cubic"
  )
  testthat::expect_identical(mc$year, 2010L:2015L)
  testthat::expect_equal(mc$arable_ha + mc$permanent_ha, mc$cropland_ha)
  testthat::expect_equal(
    mc$source[mc$year %in% c(2012L, 2013L)],
    rep("fao_monotone_cubic", 2L)
  )

  # max_gap = 1 blocks the 2-year gap (2012-2013).
  mc_b1 <- whep::get_arable_permanent_land(
    years = 2010L:2015L,
    data = fao_gap,
    imputation_method = "monotone_cubic",
    max_gap = 1
  )
  testthat::expect_identical(mc_b1$year, c(2010L, 2011L, 2014L, 2015L))

  # ssm_proxy fills post-1961 interior FAO gaps with local SSM (no LUH2 proxy)
  # and stamps honest provenance "fao_ssm_local" instead of "fao_ssm_proxy".
  sp_gap <- whep::get_arable_permanent_land(
    years = 2010L:2015L,
    data = fao_gap,
    imputation_method = "ssm_proxy",
    include_uncertainty = TRUE
  )
  testthat::expect_identical(sp_gap$year, 2010L:2015L)
  testthat::expect_equal(
    sp_gap$arable_ha + sp_gap$permanent_ha,
    sp_gap$cropland_ha
  )
  testthat::expect_identical(
    sp_gap$source[sp_gap$year %in% c(2012L, 2013L)],
    rep("fao_ssm_local", 2L)
  )
  testthat::expect_identical(
    sp_gap$source[!sp_gap$year %in% c(2012L, 2013L)],
    rep("fao", 4L)
  )
  testthat::expect_true(all(
    is.finite(sp_gap$value_sd_log[sp_gap$year %in% c(2012L, 2013L)]) &
      sp_gap$value_sd_log[sp_gap$year %in% c(2012L, 2013L)] > 0
  ))
})

testthat::test_that("build_fao_arable_fallow_extension supports bounded carry_forward, panel methods, and opt-in uncertainty", {
  # Four European polities with trending fodder (2003) that lapses in 2020-2022.
  pols <- c(
    "ESP-1939-2025",
    "FRA-1871-2025",
    "ITA-1947-2025",
    "PRT-1910-2025"
  )
  yrs <- 2015L:2022L
  base_rows <- purrr::map(seq_along(pols), function(i) {
    fod_yrs <- 2016L:2019L
    fod_ha <- (100 + 20 * i) * exp(0.08 * (fod_yrs - 2016L))
    dplyr::bind_rows(
      tibble::tibble(
        year = fod_yrs,
        polity_code = pols[[i]],
        item_cbs_code = 2003L,
        impact_u = fod_ha
      ),
      tibble::tibble(
        year = yrs,
        polity_code = pols[[i]],
        item_cbs_code = 2511L,
        impact_u = 800 + 50 * i
      )
    )
  })
  base_pol <- dplyr::bind_rows(base_rows)
  ap_pol <- tidyr::expand_grid(polity_code = pols, year = yrs) |>
    dplyr::mutate(arable_ha = 1500, permanent_ha = 0)
  empty_tg <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    item_cbs_code = integer(),
    impact_u = numeric()
  )

  # Legacy carry_forward default matches explicit legacy bitwise.
  leg1 <- suppressWarnings(whep::build_fao_arable_fallow_extension(
    base_extension = base_pol,
    arable_permanent = ap_pol,
    temporary_grassland = empty_tg,
    items_prod_full = .fodder_break_items(),
    fodder_gap = "carry_forward"
  ))
  leg2 <- suppressWarnings(whep::build_fao_arable_fallow_extension(
    base_extension = base_pol,
    arable_permanent = ap_pol,
    temporary_grassland = empty_tg,
    items_prod_full = .fodder_break_items(),
    fodder_gap = "carry_forward",
    imputation_method = "legacy",
    max_gap = Inf,
    max_jump = Inf,
    breaks = NULL,
    include_uncertainty = FALSE
  ))
  testthat::expect_identical(leg1, leg2)
  testthat::expect_false("imputation_status" %in% names(leg1))

  # max_gap = 1 carries fodder into 2020 only, not 2021-2022.
  leg_g1 <- suppressWarnings(whep::build_fao_arable_fallow_extension(
    base_extension = base_pol,
    arable_permanent = ap_pol,
    temporary_grassland = empty_tg,
    items_prod_full = .fodder_break_items(),
    fodder_gap = "carry_forward",
    max_gap = 1
  ))
  fod_yrs_g1 <- sort(unique(leg_g1$year[leg_g1$item_cbs_code == 2003L]))
  testthat::expect_identical(fod_yrs_g1, 2016L:2020L)

  # breaks = 2020 prevents carry-forward across 2020.
  leg_brk <- suppressWarnings(whep::build_fao_arable_fallow_extension(
    base_extension = base_pol,
    arable_permanent = ap_pol,
    temporary_grassland = empty_tg,
    items_prod_full = .fodder_break_items(),
    fodder_gap = "carry_forward",
    breaks = 2020
  ))
  testthat::expect_identical(
    sort(unique(leg_brk$year[leg_brk$item_cbs_code == 2003L])),
    2016L:2019L
  )

  # Panel methods (monotone_cubic, kalman_llt, ssm_peer) reconcile to arable_ha,
  # never invent pre-2016 fodder, and expose opt-in uncertainty.
  for (m in c("monotone_cubic", "kalman_llt", "ssm_peer")) {
    out <- suppressWarnings(whep::build_fao_arable_fallow_extension(
      base_extension = base_pol,
      arable_permanent = ap_pol,
      temporary_grassland = empty_tg,
      items_prod_full = .fodder_break_items(),
      fodder_gap = "carry_forward",
      imputation_method = m,
      max_gap = 2,
      include_uncertainty = TRUE
    ))
    totals <- out |>
      dplyr::summarise(s = sum(.data$impact_u), .by = c("polity_code", "year"))
    testthat::expect_equal(totals$s, rep(1500, nrow(totals)), tolerance = 1e-8)
    fod_yrs_m <- sort(unique(out$year[out$item_cbs_code == 2003L]))
    # Never invents 2015 (pre-start) and honours max_gap = 2 (stops at 2021).
    testthat::expect_identical(fod_yrs_m, 2016L:2021L)
    obs_fod <- dplyr::filter(
      out,
      .data$item_cbs_code == 2003L,
      .data$year <= 2019L
    )
    imp_fod <- dplyr::filter(
      out,
      .data$item_cbs_code == 2003L,
      .data$year > 2019L
    )
    testthat::expect_true(all(obs_fod$imputation_status == "observed"))
    testthat::expect_true(all(imp_fod$imputation_status == "imputed"))
    if (m %in% c("kalman_llt", "ssm_peer")) {
      testthat::expect_true(all(
        is.finite(imp_fod$value_sd_log) & imp_fod$value_sd_log > 0
      ))
      testthat::expect_true(all(
        imp_fod$value_lower < imp_fod$impact_u &
          imp_fod$impact_u < imp_fod$value_upper
      ))
    }
  }

  # Validation aborts on invalid arguments.
  testthat::expect_error(
    whep::get_arable_permanent_land(data = .rl_raw_fixture(), max_gap = -1)
  )
  testthat::expect_error(
    whep::get_arable_permanent_land(data = .rl_raw_fixture(), max_jump = 0.5)
  )
  testthat::expect_error(
    whep::get_arable_permanent_land(data = .rl_raw_fixture(), breaks = "bad")
  )
  testthat::expect_error(
    whep::get_arable_permanent_land(
      data = .rl_raw_fixture(),
      include_uncertainty = "yes"
    )
  )
})

testthat::test_that("kalman_llt handles 3-anchor constant series without NA variance crash", {
  # Mirrors real FAOSTAT LandUse polity SRH-1953-1964 (3 constant years).
  fao_const3 <- tibble::tribble(
    ~polity_code,    ~item_code, ~element, ~unit,     ~year, ~value,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 1961L, 1000,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 1961L, 700,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 1962L, 1000,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 1962L, 700,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 1963L, 1000,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 1963L, 700
  )
  luh2_c3 <- tibble::tribble(
    ~polity_code,    ~year, ~Land_Use, ~Area_Mha,
    "ESP-1939-2025", 1959L, "c3ann",   0.7,
    "ESP-1939-2025", 1959L, "c3per",   0.3,
    "ESP-1939-2025", 1960L, "c3ann",   0.7,
    "ESP-1939-2025", 1960L, "c3per",   0.3,
    "ESP-1939-2025", 1961L, "c3ann",   0.7,
    "ESP-1939-2025", 1961L, "c3per",   0.3
  )
  res <- whep::get_arable_permanent_land(
    years = 1959L:1963L,
    data = fao_const3,
    luh2_data = luh2_c3,
    imputation_method = "kalman_llt",
    include_uncertainty = TRUE
  )
  testthat::expect_identical(res$year, 1959L:1963L)
  testthat::expect_equal(res$cropland_ha, rep(1e6, 5L), tolerance = 1e-6)
  testthat::expect_equal(res$arable_ha + res$permanent_ha, res$cropland_ha)

  # Must run true kalman_llt directly rather than silently falling back to
  # ssm_local (whep#1786 fixed 3-anchor variance in R/panel_model.R).
  panel_ref <- tibble::tibble(
    polity_code = "ESP-1939-2025",
    year = 1959L:1963L,
    cropland_ha = c(NA_real_, NA_real_, 1e6, 1e6, 1e6)
  )
  direct_llt <- whep::impute_whep_panel(
    panel_ref,
    cropland_ha,
    time_col = year,
    .by = "polity_code",
    method = "kalman_llt",
    options = list(denoise_observed = FALSE, beyond_cap = "leave_open")
  )
  pre_idx <- res$year < 1961L
  testthat::expect_equal(
    res$value_sd_log[pre_idx],
    direct_llt$sd_log[direct_llt$year < 1961L],
    tolerance = 1e-8
  )
})

testthat::test_that("build_fao_arable_fallow_extension preserves Policy 8 uncertainty column types on zero-row outputs", {
  empty_base <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    impact_u = numeric()
  )
  empty_ap <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    arable_ha = numeric(),
    permanent_ha = numeric()
  )
  empty_tg <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    item_cbs_code = integer(),
    impact_u = numeric()
  )
  for (m in c("legacy", "kalman_llt")) {
    out <- whep::build_fao_arable_fallow_extension(
      base_extension = empty_base,
      arable_permanent = empty_ap,
      temporary_grassland = empty_tg,
      fodder_gap = "carry_forward",
      imputation_method = m,
      include_uncertainty = TRUE
    )
    testthat::expect_identical(nrow(out), 0L)
    testthat::expect_true(is.character(out$imputation_status))
    testthat::expect_true(is.double(out$value_sd_log))
    testthat::expect_true(is.double(out$value_lower))
    testthat::expect_true(is.double(out$value_upper))
  }
})

testthat::test_that("vectorized fallow reconciliation matches attribute_fallow_to_crops and handles fallbacks", {
  items <- tibble::tribble(
    ~item_cbs_code, ~Herb_Woody,
    2511L,          "Herbaceous",
    2513L,          "Herbaceous",
    2003L,          "Herbaceous",
    2560L,          "Woody"
  )
  ap <- tibble::tribble(
    ~polity_code,    ~year, ~arable_ha, ~permanent_ha,
    "ESP-1939-2025", 2018L, 1000,       200,
    "ESP-1939-2025", 2019L, 500,        200,
    "FRA-1800-2025", 2018L, 1000,       150,
    "FRA-1800-2025", 2019L, 1000,       150
  )
  # ESP 2018 has fallow slack (base 700 < 1000); ESP 2019 overshoots (700 > 500).
  # FRA 2018 has valid weights; FRA 2019 gets negative weight -> cropped fallback.
  base <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2018L, "ESP-1939-2025", 2511L,          400,
    2018L, "ESP-1939-2025", 2513L,          200,
    2018L, "ESP-1939-2025", 2003L,          100,
    2018L, "ESP-1939-2025", 2560L,          180,
    2019L, "ESP-1939-2025", 2511L,          400,
    2019L, "ESP-1939-2025", 2513L,          200,
    2019L, "ESP-1939-2025", 2003L,          100,
    2019L, "ESP-1939-2025", 2560L,          180,
    2018L, "FRA-1800-2025", 2511L,          500,
    2018L, "FRA-1800-2025", 2513L,          200,
    2018L, "FRA-1800-2025", 2560L,          100,
    2019L, "FRA-1800-2025", 2511L,          500,
    2019L, "FRA-1800-2025", 2513L,          200,
    2019L, "FRA-1800-2025", 2560L,          100
  )
  tg <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    item_cbs_code = integer(),
    impact_u = numeric()
  )
  wt_yr <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs_code, ~weight,
    "ESP-1939-2025", 2018L, 2511L,          3,
    "ESP-1939-2025", 2018L, 2513L,          1,
    "ESP-1939-2025", 2018L, 2003L,          0,
    "ESP-1939-2025", 2019L, 2511L,          1,
    "FRA-1800-2025", 2018L, 2511L,          1,
    "FRA-1800-2025", 2018L, 2513L,          3,
    "FRA-1800-2025", 2019L, 2511L,          -5,
    "FRA-1800-2025", 2019L, 2513L,          1
  )

  out <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap,
    base_extension = base,
    fallow_weights = wt_yr,
    temporary_grassland = tg,
    items_prod_full = items
  )
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_null(attr(out, ".internal.selfref"))

  # ESP 2018: fallow 300 split 3:1:0 -> 625, 275, 100.
  esp18 <- out[out$polity_code == "ESP-1939-2025" & out$year == 2018L, ]
  testthat::expect_equal(
    esp18$impact_u[match(c(2511L, 2513L, 2003L, 2560L), esp18$item_cbs_code)],
    c(625, 275, 100, 200),
    tolerance = 1e-12
  )
  # ESP 2019: overshoot 700 -> scaled to 500 proportionally.
  esp19 <- out[out$polity_code == "ESP-1939-2025" & out$year == 2019L, ]
  testthat::expect_equal(
    sum(esp19$impact_u[esp19$item_cbs_code != 2560L]),
    500,
    tolerance = 1e-12
  )
  # FRA 2018 uses weights 1:3 (fallow 300 -> +75, +225).
  fra18 <- out[out$polity_code == "FRA-1800-2025" & out$year == 2018L, ]
  testthat::expect_equal(
    fra18$impact_u[match(c(2511L, 2513L), fra18$item_cbs_code)],
    c(575, 425),
    tolerance = 1e-12
  )
  # FRA 2019 negative weight falls back to cropped area 500:200.
  fra19 <- out[out$polity_code == "FRA-1800-2025" & out$year == 2019L, ]
  testthat::expect_equal(
    fra19$impact_u[match(c(2511L, 2513L), fra19$item_cbs_code)],
    c(500 + 300 * 500 / 700, 200 + 300 * 200 / 700),
    tolerance = 1e-12
  )

  # Restricted provenance carries through all exported functions cleanly.
  r_base <- whep:::.mark_restricted_derived(base)
  r_out <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap,
    base_extension = r_base,
    temporary_grassland = tg,
    items_prod_full = items
  )
  testthat::expect_identical(whep::whep_data_access(r_out), "restricted")
  r_fod <- whep::check_fodder_land_share(r_out, items_prod_full = items)
  r_cmp <- whep::check_arable_composition(r_out, items_prod_full = items)
  testthat::expect_identical(whep::whep_data_access(r_fod), "restricted")
  testthat::expect_identical(whep::whep_data_access(r_cmp), "restricted")
  testthat::expect_null(attr(r_fod, ".internal.selfref"))
  testthat::expect_null(attr(r_cmp, ".internal.selfref"))

  rl_in <- tibble::tribble(
    ~polity_code,    ~item_code, ~element, ~unit,     ~year, ~value,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 1961L, 1000,
    "ESP-1939-2025", 6621L,      "Area",   "1000 Ha", 1961L, 700,
    "ESP-1939-2025", 6650L,      "Area",   "1000 ha", 1961L, 300
  )
  r_rl <- whep:::.mark_restricted_derived(rl_in)
  r_apl <- whep::get_arable_permanent_land(years = 1961L, data = r_rl)
  testthat::expect_identical(whep::whep_data_access(r_apl), "restricted")
  testthat::expect_null(attr(r_apl, ".internal.selfref"))

  # Zero-base arable rows with positive target abort loudly on earliest year.
  zero_base <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2018L, "ESP-1939-2025", 2511L,          0,
    2018L, "ESP-1939-2025", 2560L,          100
  )
  testthat::expect_error(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap[1L, ],
      base_extension = zero_base,
      temporary_grassland = tg,
      items_prod_full = items
    ),
    "Arable totals do not reconcile"
  )
})

# ---- Direct invariants, boundary ingest, and edge-case coverage -------------

testthat::test_that("get_arable_permanent_land example, RL ingest, polity splits, and input_dir work offline", {
  testthat::skip_if_not_installed("pointblank")

  ex <- whep::get_arable_permanent_land(example = TRUE)
  testthat::expect_gt(nrow(ex), 0L)
  pointblank::expect_col_exists(
    ex,
    c(
      "polity_code",
      "year",
      "arable_ha",
      "permanent_ha",
      "cropland_ha",
      "source",
      "reporting_polity_code"
    )
  )
  testthat::expect_equal(ex$arable_ha + ex$permanent_ha, ex$cropland_ha)
  testthat::expect_true(all(ex$arable_ha >= 0 & ex$permanent_ha >= 0))

  # FAOSTAT aggregate China (351) is dropped; Sudan 206/276/277 resolve cleanly
  # by year without artificial folding.
  rl_split <- tibble::tribble(
    ~"Area Code", ~"Item Code", ~Element, ~Unit,     ~Year, ~Value,
    351L,         6620L,        "Area",   "1000 ha", 2011L, 120000,
    351L,         6621L,        "Area",   "1000 ha", 2011L, 100000,
    206L,         6620L,        "Area",   "1000 ha", 2011L, 20000,
    206L,         6621L,        "Area",   "1000 ha", 2011L, 19800,
    276L,         6620L,        "Area",   "1000 ha", 2012L, 16000,
    276L,         6621L,        "Area",   "1000 ha", 2012L, 15850,
    277L,         6620L,        "Area",   "1000 ha", 2012L, 4000,
    277L,         6621L,        "Area",   "1000 ha", 2012L, 3950
  )
  out_split <- whep::get_arable_permanent_land(
    years = c(2011L, 2012L),
    data = rl_split
  )
  testthat::expect_setequal(
    out_split$polity_code,
    c("SUD-1956-2011", "SDN-2011-2025", "SSD-2011-2025")
  )
  testthat::expect_equal(
    out_split$arable_ha + out_split$permanent_ha,
    out_split$cropland_ha
  )

  # Component inference in .fao_rl_to_wide(): all-permanent, explicit zero
  # arable, all-arable, zero cropland dropped, missing cropland dropped,
  # and duplicate (polity_code, year, item_code) summed.
  rl_comp <- tibble::tribble(
    ~polity_code,    ~year, ~item_code, ~ha,
    "MHL-1874-2025", 2010L, 6620L,      500,
    "MHL-1874-2025", 2010L, 6650L,      500,
    "KIR-1979-2025", 2010L, 6620L,      300,
    "KIR-1979-2025", 2010L, 6621L,      0,
    "KIR-1979-2025", 2010L, 6650L,      300,
    "AUS-1901-2025", 2010L, 6620L,      600,
    "AUS-1901-2025", 2010L, 6620L,      400,
    "AUS-1901-2025", 2010L, 6621L,      1000,
    "FRO-1850-2025", 2010L, 6620L,      0,
    "FRO-1850-2025", 2010L, 6621L,      0,
    "GRL-1953-2025", 2010L, 6621L,      200
  )
  wide <- whep:::.fao_rl_to_wide(rl_comp)
  testthat::expect_setequal(
    wide$polity_code,
    c("AUS-1901-2025", "KIR-1979-2025", "MHL-1874-2025")
  )
  testthat::expect_equal(wide$arable_ha + wide$permanent_ha, wide$cropland_ha)
  mhl <- wide[wide$polity_code == "MHL-1874-2025", ]
  testthat::expect_equal(mhl$arable_ha, 0)
  testthat::expect_equal(mhl$permanent_ha, 500)
  aus <- wide[wide$polity_code == "AUS-1901-2025", ]
  testthat::expect_equal(aus$cropland_ha, 1000)
  testthat::expect_equal(aus$permanent_ha, 0)

  # Name-based local CSV schema matches code-based schema identically.
  named_rl <- tibble::tribble(
    ~area_code, ~item,             ~year, ~value,
    10L,        "Cropland",        2010L, 1000,
    10L,        "Arable land",     2010L, 700,
    10L,        "Permanent crops", 2010L, 300
  )
  out_named <- whep::get_arable_permanent_land(years = 2010L, data = named_rl)
  out_coded <- whep::get_arable_permanent_land(
    years = 2010L,
    data = .rl_raw_fixture()
  )
  testthat::expect_identical(out_named, out_coded)

  # input_dir reads CSV and parquet cleanly, and aborts when empty.
  testthat::skip_if_not_installed("withr")
  dir_csv <- withr::local_tempdir()
  data.table::fwrite(
    .rl_raw_fixture(),
    file.path(dir_csv, "faostat_land_use.csv")
  )
  out_csv <- whep::get_arable_permanent_land(years = 2010L, input_dir = dir_csv)
  testthat::expect_identical(out_csv, out_coded)

  dir_empty <- withr::local_tempdir()
  testthat::expect_error(
    whep::get_arable_permanent_land(years = 2010L, input_dir = dir_empty),
    "No FAOSTAT RL land-use file found"
  )

  if (requireNamespace("nanoparquet", quietly = TRUE)) {
    dir_pq <- withr::local_tempdir()
    nanoparquet::write_parquet(
      .rl_raw_fixture(),
      file.path(dir_pq, "land_use.parquet")
    )
    out_pq <- whep::get_arable_permanent_land(years = 2010L, input_dir = dir_pq)
    testthat::expect_identical(out_pq, out_coded)
  }

  # Caller-owned data.tables are never mutated in place.
  dt_fao <- data.table::as.data.table(.rl_raw_fixture())
  dt_fao[, Year := 1961L]
  dt_luh2 <- data.table::data.table(
    ISO3 = c("AUS", "AUS", "AUS", "AUS"),
    Year = c(1960L, 1960L, 1961L, 1961L),
    Land_Use = c("c3ann", "c3per", "c3ann", "c3per"),
    Area_Mha = c(7, 3, 7, 3)
  )
  fao_names <- as.character(names(dt_fao))
  luh2_names <- as.character(names(dt_luh2))
  out_dt <- whep::get_arable_permanent_land(
    years = 1960L:1961L,
    data = dt_fao,
    luh2_data = dt_luh2
  )
  testthat::expect_identical(names(dt_fao), fao_names)
  testthat::expect_identical(names(dt_luh2), luh2_names)
  testthat::expect_identical(nrow(out_dt), 2L)
})

testthat::test_that("pre-1961 backcast handles clamping, missing 1961 anchor, zero rows, legacy uncertainty, and luh2 provenance", {
  # Pre-1961-only request returns only pre-1961 LUH2 rows, and extreme
  # perennial share ratios clamp cleanly to [0, 1].
  fao_anc <- tibble::tribble(
    ~polity_code,    ~item_code, ~element, ~unit,     ~year, ~value,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 1961L, 1000,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 1961L, 400,
    "FRA-1871-2025", 6620L,      "Area",   "1000 ha", 1961L, 2000,
    "FRA-1871-2025", 6621L,      "Area",   "1000 ha", 1961L, 1600
  )
  # ESP: LUH2 permfrac triples from 0.1 (1961) to 0.3 (1950), so 0.6 * 3 = 1.8
  # must clamp to 1.0. FRA: LUH2 permfrac1961 == 0 -> keeps FAO 1961 share 0.2.
  luh2_edge <- tibble::tribble(
    ~polity_code,    ~year, ~Land_Use, ~Area_Mha,
    "ESP-1939-2025", 1950L, "c3ann",   7,
    "ESP-1939-2025", 1950L, "c3per",   3,
    "ESP-1939-2025", 1961L, "c3ann",   9,
    "ESP-1939-2025", 1961L, "c3per",   1,
    "FRA-1871-2025", 1950L, "c3ann",   8,
    "FRA-1871-2025", 1950L, "c3per",   2,
    "FRA-1871-2025", 1961L, "c3ann",   10
  )
  pre_only <- whep::get_arable_permanent_land(
    years = 1950L,
    data = fao_anc,
    luh2_data = luh2_edge
  )
  testthat::expect_identical(unique(pre_only$year), 1950L)
  testthat::expect_true(all(pre_only$source == "luh2"))
  testthat::expect_equal(
    pre_only$arable_ha + pre_only$permanent_ha,
    pre_only$cropland_ha
  )
  testthat::expect_true(all(
    pre_only$arable_ha >= 0 & pre_only$permanent_ha >= 0
  ))
  esp50 <- pre_only[pre_only$polity_code == "ESP-1939-2025", ]
  testthat::expect_equal(esp50$permanent_ha, esp50$cropland_ha)
  testthat::expect_equal(esp50$arable_ha, 0)
  fra50 <- pre_only[pre_only$polity_code == "FRA-1871-2025", ]
  testthat::expect_equal(fra50$permanent_ha / fra50$cropland_ha, 0.2)

  # Legacy include_uncertainty = TRUE stamps observed FAO and imputed LUH2.
  leg_unc <- whep::get_arable_permanent_land(
    years = c(1950L, 1961L),
    data = fao_anc,
    luh2_data = luh2_edge,
    include_uncertainty = TRUE
  )
  obs_u <- leg_unc[leg_unc$source == "fao", ]
  imp_u <- leg_unc[leg_unc$source == "luh2", ]
  testthat::expect_true(all(obs_u$imputation_status == "observed"))
  testthat::expect_true(all(obs_u$value_sd_log == 0))
  testthat::expect_equal(obs_u$value_lower, obs_u$cropland_ha)
  testthat::expect_equal(obs_u$value_upper, obs_u$cropland_ha)
  testthat::expect_true(all(imp_u$imputation_status == "imputed"))
  testthat::expect_true(all(is.na(imp_u$value_sd_log)))

  # Restricted provenance on luh2_data alone propagates and blocks publish.
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  out_r_luh2 <- whep::get_arable_permanent_land(
    years = c(1950L, 1961L),
    data = fao_anc,
    luh2_data = whep::whep_carry_access(luh2_edge, tag)
  )
  testthat::expect_identical(whep::whep_data_access(out_r_luh2), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(out_r_luh2),
    class = "whep_restricted_publish"
  )

  # Missing 1961 FAO anchor yields no backcast rows without error.
  fao_1970 <- dplyr::mutate(fao_anc, year = 1970L)
  out_no_anc <- whep::get_arable_permanent_land(
    years = c(1950L, 1970L),
    data = fao_1970,
    luh2_data = luh2_edge
  )
  testthat::expect_identical(unique(out_no_anc$year), 1970L)

  # Zero-row output (only unmapped China 351) keeps typed columns with/without
  # include_uncertainty.
  china_only <- tibble::tribble(
    ~"Area Code", ~"Item Code", ~Element, ~Unit,     ~Year, ~Value,
    351L,         6620L,        "Area",   "1000 ha", 2010L, 1000,
    351L,         6621L,        "Area",   "1000 ha", 2010L, 700
  )
  for (inc_u in c(FALSE, TRUE)) {
    out_0 <- whep::get_arable_permanent_land(
      years = 2010L,
      data = china_only,
      include_uncertainty = inc_u
    )
    testthat::expect_identical(nrow(out_0), 0L)
    testthat::expect_identical("imputation_status" %in% names(out_0), inc_u)
  }

  # .luh2_bridge_iso3c_polity() handles 0-row and unknown ISO3 tables cleanly.
  empty_dt <- data.table::data.table(
    iso3c = character(),
    year = integer(),
    Area_Mha = numeric()
  )
  b0 <- whep:::.luh2_bridge_iso3c_polity(empty_dt)
  testthat::expect_identical(nrow(b0), 0L)
  testthat::expect_true("polity_code" %in% names(b0))
  b_unk <- whep:::.luh2_bridge_iso3c_polity(data.table::data.table(
    iso3c = "ZZZ",
    year = 2000L,
    Area_Mha = 1
  ))
  testthat::expect_identical(nrow(b_unk), 0L)

  # Invalid breaks / method aborts; empty numeric breaks equals NULL.
  testthat::expect_error(
    whep::get_arable_permanent_land(
      data = .rl_raw_fixture(),
      breaks = c(2000, NA)
    )
  )
  testthat::expect_error(
    whep::get_arable_permanent_land(data = .rl_raw_fixture(), breaks = Inf)
  )
  testthat::expect_error(
    whep::get_arable_permanent_land(
      data = .rl_raw_fixture(),
      imputation_method = "bogus"
    ),
    class = "rlang_error"
  )
  testthat::expect_identical(
    whep::get_arable_permanent_land(
      years = 2010L,
      data = .rl_raw_fixture(),
      breaks = numeric(0)
    ),
    whep::get_arable_permanent_land(years = 2010L, data = .rl_raw_fixture())
  )
})

testthat::test_that("interior FAO gap filling handles zero-perennial, max_jump, and regime breaks", {
  # All-arable polity (permanent_ha == 0 everywhere) with 2-year interior gap.
  fao_p0 <- tibble::tribble(
    ~polity_code,    ~item_code, ~element, ~unit,     ~year, ~value,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 2010L, 1000,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 2010L, 1000,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 2011L, 1020,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 2011L, 1020,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 2014L, 1080,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 2014L, 1080,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 2015L, 1100,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 2015L, 1100
  )
  for (m in c("monotone_cubic", "ssm_proxy")) {
    out_p0 <- whep::get_arable_permanent_land(
      years = 2010L:2015L,
      data = fao_p0,
      imputation_method = m
    )
    testthat::expect_identical(out_p0$year, 2010L:2015L)
    testthat::expect_true(all(out_p0$permanent_ha == 0))
    testthat::expect_equal(out_p0$arable_ha, out_p0$cropland_ha)
  }

  # 5x jump across 2011 -> 2014 is blocked by max_jump = 2.
  fao_jmp <- tibble::tribble(
    ~polity_code,    ~item_code, ~element, ~unit,     ~year, ~value,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 2010L, 1000,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 2010L, 700,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 2011L, 1000,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 2011L, 700,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 2014L, 5000,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 2014L, 3500,
    "ESP-1939-2025", 6620L,      "Area",   "1000 ha", 2015L, 5000,
    "ESP-1939-2025", 6621L,      "Area",   "1000 ha", 2015L, 3500
  )
  out_jmp <- whep::get_arable_permanent_land(
    years = 2010L:2015L,
    data = fao_jmp,
    imputation_method = "monotone_cubic",
    max_jump = 2
  )
  testthat::expect_identical(out_jmp$year, c(2010L, 2011L, 2014L, 2015L))

  # Regime break isolates pre-break (1000) and post-break (2000) segments.
  fao_step <- fao_jmp |>
    dplyr::mutate(
      value = dplyr::if_else(
        .data$year >= 2014L,
        .data$value * 0.4,
        .data$value
      )
    )
  out_b13 <- whep::get_arable_permanent_land(
    years = 2010L:2015L,
    data = fao_step,
    imputation_method = "monotone_cubic",
    breaks = 2013
  )
  testthat::expect_equal(
    out_b13$cropland_ha / 1000,
    c(1000, 1000, 1000, 2000, 2000, 2000),
    tolerance = 1e-6
  )
})

testthat::test_that("build_fao_arable_fallow_extension covers weight schemas, temp grassland bases, NULL mocks, and provenance", {
  items <- tibble::tribble(
    ~item_cbs_code, ~Herb_Woody,
    2511L,          "Herbaceous",
    2513L,          "Herbaceous",
    2003L,          "Herbaceous",
    2560L,          "Woody"
  )
  empty_tg <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    item_cbs_code = integer(),
    impact_u = numeric()
  )
  base <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2019L, "ESP-1939-2025", 2511L,          300,
    2019L, "ESP-1939-2025", 2513L,          100,
    2019L, "ESP-1939-2025", 2560L,          100,
    2019L, "FRA-1871-2025", 2511L,          200,
    2019L, "FRA-1871-2025", 2513L,          200,
    2019L, "PRT-1910-2025", 2511L,          150
  )
  # ESP has fallow slack (600 vs 400); FRA has Inf weight -> fallback; PRT has
  # no ap row -> keeps base unchanged; ESP perennial target is 0 -> dropped.
  ap <- tibble::tribble(
    ~polity_code,    ~year, ~arable_ha, ~permanent_ha,
    "ESP-1939-2025", 2019L, 600,        0,
    "FRA-1871-2025", 2019L, 600,        0
  )
  # Static polity_code weights with perennial item (stripped), duplicate row,
  # and Inf weight on FRA (triggers cropped-area fallback).
  wt_stat <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~weight,
    "ESP-1939-2025", 2511L,          3,
    "ESP-1939-2025", 2511L,          3,
    "ESP-1939-2025", 2513L,          1,
    "ESP-1939-2025", 2560L,          99,
    "FRA-1871-2025", 2511L,          Inf,
    "FRA-1871-2025", 2513L,          1
  )
  out <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap,
    base_extension = base,
    fallow_weights = wt_stat,
    temporary_grassland = empty_tg,
    items_prod_full = items
  )
  esp <- out[out$polity_code == "ESP-1939-2025", ]
  # Perennial 2560 dropped (permanent_ha == 0); fallow 200 split 3:1.
  testthat::expect_identical(esp$item_cbs_code, c(2511L, 2513L))
  testthat::expect_equal(esp$impact_u, c(450, 150), tolerance = 1e-12)
  fra <- out[out$polity_code == "FRA-1871-2025", ]
  testthat::expect_equal(fra$impact_u, c(300, 300), tolerance = 1e-12)
  prt <- out[out$polity_code == "PRT-1910-2025", ]
  testthat::expect_equal(prt$impact_u, 150, tolerance = 1e-12)

  # Year-varying area_code weights (area 10 -> AUS-1901-2025), 0-row area_code
  # weights, and missing key abort.
  base_aus <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2019L, "AUS-1901-2025", 2511L,          300,
    2019L, "AUS-1901-2025", 2513L,          100
  )
  ap_aus <- tibble::tribble(
    ~polity_code,    ~year, ~arable_ha, ~permanent_ha,
    "AUS-1901-2025", 2019L, 600,        0
  )
  wt_area_yr <- tibble::tribble(
    ~area_code, ~year, ~item_cbs_code, ~weight,
    10L,        2019L, 2511L,          1,
    10L,        2019L, 2513L,          3
  )
  out_ay <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap_aus,
    base_extension = base_aus,
    fallow_weights = wt_area_yr,
    temporary_grassland = empty_tg,
    items_prod_full = items
  )
  testthat::expect_equal(out_ay$impact_u, c(350, 250), tolerance = 1e-12)

  wt_area_0 <- tibble::tibble(
    area_code = integer(),
    item_cbs_code = integer(),
    weight = numeric()
  )
  out_a0 <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap[1L, ],
    base_extension = base[base$polity_code == "ESP-1939-2025", ],
    fallow_weights = wt_area_0,
    temporary_grassland = empty_tg,
    items_prod_full = items
  )
  testthat::expect_equal(sum(out_a0$impact_u), 600, tolerance = 1e-12)

  testthat::expect_error(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap[1L, ],
      base_extension = base[base$polity_code == "ESP-1939-2025", ],
      fallow_weights = tibble::tibble(item_cbs_code = 2511L, weight = 1),
      temporary_grassland = empty_tg,
      items_prod_full = items
    ),
    class = "whep_missing_polity_key"
  )

  # Zero-area arable crop rescued by positive fallow_weights reconciles to target.
  zero_ar <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2019L, "ESP-1939-2025", 2511L,          0
  )
  out_resc <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap[1L, ],
    base_extension = zero_ar,
    fallow_weights = tibble::tibble(
      polity_code = "ESP-1939-2025",
      item_cbs_code = 2511L,
      weight = 1
    ),
    temporary_grassland = empty_tg,
    items_prod_full = items
  )
  testthat::expect_equal(out_resc$impact_u, 600, tolerance = 1e-12)

  # All temp_grassland_basis modes with mocked .fetch_fao_rl() + missing col abort.
  fao_6633 <- tibble::tribble(
    ~"Area Code", ~"Item Code", ~Element, ~Unit,     ~Year, ~Value, ~Flag,
    2L,           6633L,        "Area",   "1000 ha", 2019L, 0.0,    "A",
    2L,           6633L,        "Area",   "1000 ha", 2020L, 0.25,   "I"
  )
  base_afg <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2019L, "AFG-1919-2025", 2511L,          500,
    2020L, "AFG-1919-2025", 2511L,          500
  )
  ap_afg <- tibble::tribble(
    ~polity_code,    ~year, ~arable_ha, ~permanent_ha,
    "AFG-1919-2025", 2019L, 1000,       0,
    "AFG-1919-2025", 2020L, 1000,       0
  )
  tg_afg <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs_code, ~impact_u,
    "AFG-1919-2025", 2019L, 3002L,          100
  )
  out_fao_all <- testthat::with_mocked_bindings(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap_afg,
      base_extension = base_afg,
      items_prod_full = items,
      temp_grassland_basis = "fao_all"
    ),
    .fetch_fao_rl = function(...) fao_6633,
    .package = "whep"
  )
  testthat::expect_identical(
    out_fao_all$temp_grassland_source,
    c("fao_6633_all", "fao_6633_all")
  )
  testthat::expect_equal(out_fao_all$temp_grassland_netted_ha, c(0, 250))
  testthat::expect_equal(
    out_fao_all$impact_u + out_fao_all$temp_grassland_netted_ha,
    c(1000, 1000)
  )

  out_none <- whep::build_fao_arable_fallow_extension(
    arable_permanent = ap_afg,
    base_extension = base_afg,
    temporary_grassland = tg_afg,
    items_prod_full = items,
    temp_grassland_basis = "none"
  )
  testthat::expect_identical(
    out_none$temp_grassland_source,
    c("not_netted", "not_netted")
  )
  testthat::expect_equal(out_none$temp_grassland_netted_ha, c(0, 0))

  # Missing Flag column in FAO 6633 aborts loudly.
  testthat::expect_error(
    testthat::with_mocked_bindings(
      whep:::.fao_temp_meadows_ha(official_only = TRUE),
      .fetch_fao_rl = function(...) dplyr::select(fao_6633, -"Flag"),
      .package = "whep"
    ),
    "flag"
  )

  # NULL-argument delegation paths via local_mocked_bindings() (zero pins).
  call_log <- new.env(parent = emptyenv())
  out_null <- testthat::with_mocked_bindings(
    whep::build_fao_arable_fallow_extension(
      harvested = tibble::tibble(
        year = 2019L,
        polity_code = "AFG-1919-2025",
        item_cbs_code = 2511L,
        harvested_ha = 500
      ),
      items_prod_full = items,
      max_gap = 5
    ),
    build_cropgrids_land_extension = function(harvested, source) {
      call_log$cropgrids_source <- source
      base_afg[1L, ]
    },
    get_arable_permanent_land = function(years, max_gap, ...) {
      call_log$apl_years <- years
      call_log$apl_max_gap <- max_gap
      ap_afg[1L, ]
    },
    build_grassland_land_extension = function(source, grassland_metric) {
      call_log$grass_args <- c(source, grassland_metric)
      tg_afg
    },
    .package = "whep"
  )
  testthat::expect_identical(call_log$cropgrids_source, "cropgrids")
  testthat::expect_identical(call_log$apl_years, 2019L)
  testthat::expect_identical(call_log$apl_max_gap, 5)
  testthat::expect_identical(call_log$grass_args, c("luh2", "occupation"))
  testthat::expect_equal(out_null$impact_u, 900)

  # Restricted provenance carries from every individual input argument, and
  # caller-owned data.tables are not mutated in place.
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  harv_r <- whep::whep_carry_access(
    tibble::tibble(
      year = 2019L,
      polity_code = "AFG-1919-2025",
      item_cbs_code = 2511L,
      harvested_ha = 500
    ),
    tag
  )
  inputs_r <- list(
    harvested = harv_r,
    arable_permanent = whep::whep_carry_access(ap_afg[1L, ], tag),
    fallow_weights = whep::whep_carry_access(
      tibble::tibble(
        polity_code = "AFG-1919-2025",
        item_cbs_code = 2511L,
        weight = 1
      ),
      tag
    ),
    temporary_grassland = whep::whep_carry_access(tg_afg, tag)
  )
  for (nm in names(inputs_r)) {
    args <- list(
      arable_permanent = ap_afg[1L, ],
      base_extension = base_afg[1L, ],
      temporary_grassland = tg_afg,
      items_prod_full = items
    )
    args[[nm]] <- inputs_r[[nm]]
    res_r <- do.call(whep::build_fao_arable_fallow_extension, args)
    testthat::expect_identical(whep::whep_data_access(res_r), "restricted")
  }

  dt_ap <- data.table::as.data.table(ap_afg[1L, ])
  dt_base <- data.table::as.data.table(base_afg[1L, ])
  dt_tg <- data.table::as.data.table(tg_afg)
  ap_before <- dt_ap$arable_ha
  whep::build_fao_arable_fallow_extension(
    arable_permanent = dt_ap,
    base_extension = dt_base,
    temporary_grassland = dt_tg,
    items_prod_full = items
  )
  testthat::expect_identical(dt_ap$arable_ha, ap_before)
  testthat::expect_identical(
    names(dt_ap),
    c("polity_code", "year", "arable_ha", "permanent_ha")
  )
})

testthat::test_that("unsupported_target uncertainty, legacy carry_forward uncertainty, and diagnostic edge cases hold", {
  items <- tibble::tribble(
    ~item_cbs_code, ~Herb_Woody,
    2511L,          "Herbaceous",
    2003L,          "Herbaceous",
    2560L,          "Woody"
  )
  empty_tg <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    item_cbs_code = integer(),
    impact_u = numeric()
  )

  # Unallocated rows carry imputation_status == "unallocated" and NA bounds
  # while conserving total FAO cropland exactly.
  base_un <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2020L, "MHL-1874-2025", 2560L,          900,
    2020L, "BFA-1960-2025", 2511L,          100
  )
  ap_un <- tibble::tribble(
    ~polity_code,    ~year, ~arable_ha, ~permanent_ha,
    "MHL-1874-2025", 2020L, 500,        900,
    "BFA-1960-2025", 2020L, 100,        50
  )
  out_un <- suppressWarnings(whep::build_fao_arable_fallow_extension(
    arable_permanent = ap_un,
    base_extension = base_un,
    temporary_grassland = empty_tg,
    items_prod_full = items,
    unsupported_target = "unallocated",
    include_uncertainty = TRUE
  ))
  un_rows <- out_un[is.na(out_un$item_cbs_code), ]
  ob_rows <- out_un[!is.na(out_un$item_cbs_code), ]
  testthat::expect_identical(nrow(un_rows), 2L)
  testthat::expect_true(all(un_rows$imputation_status == "unallocated"))
  testthat::expect_true(all(is.na(un_rows$value_sd_log)))
  testthat::expect_true(all(ob_rows$imputation_status == "observed"))
  testthat::expect_true(all(ob_rows$value_sd_log == 0))
  # Total cropland conservation across both polities.
  testthat::expect_equal(
    sum(out_un$impact_u),
    sum(ap_un$arable_ha + ap_un$permanent_ha)
  )

  # When BOTH arable and perennial are unsupported under abort, arable fires first.
  testthat::expect_error(
    whep::build_fao_arable_fallow_extension(
      arable_permanent = ap_un,
      base_extension = base_un,
      temporary_grassland = empty_tg,
      items_prod_full = items,
      unsupported_target = "abort"
    ),
    "without arable crop rows"
  )

  # Legacy carry_forward + include_uncertainty = TRUE marks carried rows imputed.
  base_cf <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2019L, "ESP-1939-2025", 2003L,          100,
    2019L, "ESP-1939-2025", 2511L,          900,
    2020L, "ESP-1939-2025", 2511L,          900
  )
  ap_cf <- tibble::tribble(
    ~polity_code,    ~year, ~arable_ha, ~permanent_ha,
    "ESP-1939-2025", 2019L, 1200,       0,
    "ESP-1939-2025", 2020L, 1200,       0
  )
  out_cf <- suppressWarnings(whep::build_fao_arable_fallow_extension(
    arable_permanent = ap_cf,
    base_extension = base_cf,
    temporary_grassland = empty_tg,
    items_prod_full = items,
    fodder_gap = "carry_forward",
    imputation_method = "legacy",
    include_uncertainty = TRUE
  ))
  fod20 <- out_cf[out_cf$year == 2020L & out_cf$item_cbs_code == 2003L, ]
  testthat::expect_identical(fod20$imputation_status, "imputed")
  testthat::expect_true(is.na(fod20$value_sd_log))
  wht20 <- out_cf[out_cf$year == 2020L & out_cf$item_cbs_code == 2511L, ]
  testthat::expect_identical(wht20$imputation_status, "observed")
  testthat::expect_equal(wht20$value_sd_log, 0)

  # check_fodder_land_share(): zero arable_ha yields NA share, sorted last;
  # 0-row / perennial-only preserves restricted provenance.
  ext_sh <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u,
    2020L, "ESP-1939-2025", 2003L,          200,
    2020L, "ESP-1939-2025", 2511L,          800,
    2020L, "FRA-1871-2025", 2003L,          600,
    2020L, "FRA-1871-2025", 2511L,          400,
    2020L, "PRT-1910-2025", 2511L,          0
  )
  sh <- whep::check_fodder_land_share(ext_sh, items_prod_full = items)
  testthat::expect_identical(
    sh$polity_code,
    c("FRA-1871-2025", "ESP-1939-2025", "PRT-1910-2025")
  )
  testthat::expect_true(is.na(sh$fodder_share[3]))
  testthat::expect_false(sh$flagged[3])

  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  peren_only <- whep::whep_carry_access(
    tibble::tibble(
      year = 2020L,
      polity_code = "MHL-1874-2025",
      item_cbs_code = 2560L,
      impact_u = 100
    ),
    tag
  )
  sh_0 <- whep::check_fodder_land_share(peren_only, items_prod_full = items)
  testthat::expect_identical(nrow(sh_0), 0L)
  testthat::expect_identical(whep::whep_data_access(sh_0), "restricted")

  # check_arable_composition(): reported zero via temp_grassland_source counts
  # as covered, interior gap is not broken, missing netting cols emit fodder only,
  # and 0-row output preserves restricted provenance.
  ext_src <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u, ~temp_grassland_source, ~temp_grassland_netted_ha,
    2018L, "ESP-1939-2025", 2003L,          100,       "fao_6633_official",    0,
    2018L, "ESP-1939-2025", 2511L,          900,       "fao_6633_official",    0,
    2019L, "ESP-1939-2025", 2511L,          1000,      "fao_6633_official",    0,
    2020L, "ESP-1939-2025", 2003L,          100,       "absent",               0,
    2020L, "ESP-1939-2025", 2511L,          900,       "absent",               0
  )
  comp_src <- whep::check_arable_composition(ext_src, items_prod_full = items)
  fod_c <- comp_src[comp_src$term == "fodder", ]
  tg_c <- comp_src[comp_src$term == "temp_grassland_netting", ]
  testthat::expect_false(fod_c$broken)
  testthat::expect_identical(fod_c$n_years_absent, 1L)
  testthat::expect_true(tg_c$broken)
  testthat::expect_identical(tg_c$term_last_year, 2019L)
  testthat::expect_identical(tg_c$break_year, 2020L)

  comp_fod_only <- whep::check_arable_composition(
    dplyr::select(
      ext_src,
      -"temp_grassland_source",
      -"temp_grassland_netted_ha"
    ),
    items_prod_full = items
  )
  testthat::expect_identical(unique(comp_fod_only$term), "fodder")

  comp_0 <- whep::check_arable_composition(peren_only, items_prod_full = items)
  testthat::expect_identical(nrow(comp_0), 0L)
  testthat::expect_identical(whep::whep_data_access(comp_0), "restricted")

  # .item_cbs_perennial(): majority vote, missing columns, and all-NA inputs.
  mixed_items <- tibble::tribble(
    ~item_cbs_code, ~Herb_Woody,
    9001L,          "Woody",
    9001L,          "Woody",
    9001L,          "Herbaceous",
    9002L,          "Woody",
    9002L,          "Herbaceous",
    9002L,          "Herbaceous"
  )
  testthat::expect_identical(whep:::.item_cbs_perennial(mixed_items), 9001L)
  testthat::expect_identical(
    whep:::.item_cbs_perennial(tibble::tibble(item_cbs_code = 2511L)),
    integer(0L)
  )
  testthat::expect_identical(
    whep:::.item_cbs_perennial(tibble::tibble(
      item_cbs_code = NA_integer_,
      Herb_Woody = NA_character_
    )),
    integer(0L)
  )
})

# Regression tests for mechanical bugs (sparse break_year, LUH2 provenance,
# FAO 6633 unit normalization) ------------------------------------------------

testthat::test_that("check_arable_composition picks first panel year after term_last_year on sparse panels", {
  # Bug 8: .term_coverage() must pick min(panel_years[panel_years > term_last]),
  # never fabricate term_last + 1L off-panel.
  items <- tibble::tribble(
    ~item_cbs_code, ~Herb_Woody,
    2511L,          "Herbaceous",
    2003L,          "Herbaceous"
  )
  ext_sparse <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~impact_u, ~temp_grassland_source,
    2010L, "ESP-1939-2025", 2003L,          100,       "fao_6633_official",
    2010L, "ESP-1939-2025", 2511L,          900,       "fao_6633_official",
    2015L, "ESP-1939-2025", 2003L,          100,       "absent",
    2015L, "ESP-1939-2025", 2511L,          900,       "absent",
    2020L, "ESP-1939-2025", 2511L,          1000,      "absent",
    2018L, "FRA-1871-2025", 2003L,          150,       "fao_6633_official",
    2018L, "FRA-1871-2025", 2511L,          850,       "fao_6633_official",
    2019L, "FRA-1871-2025", 2511L,          1000,      "fao_6633_official",
    2020L, "FRA-1871-2025", 2511L,          1000,      "fao_6633_official"
  )
  comp <- whep::check_arable_composition(ext_sparse, items_prod_full = items)

  esp_fod <- comp[
    comp$polity_code == "ESP-1939-2025" & comp$term == "fodder",
  ]
  testthat::expect_true(esp_fod$broken)
  testthat::expect_identical(esp_fod$term_last_year, 2015L)
  testthat::expect_identical(esp_fod$break_year, 2020L)

  esp_tg <- comp[
    comp$polity_code == "ESP-1939-2025" &
      comp$term == "temp_grassland_netting",
  ]
  testthat::expect_true(esp_tg$broken)
  testthat::expect_identical(esp_tg$term_last_year, 2010L)
  testthat::expect_identical(esp_tg$break_year, 2015L)

  # Consecutive panel years still match term_last + 1L; unbroken stays NA.
  fra_fod <- comp[
    comp$polity_code == "FRA-1871-2025" & comp$term == "fodder",
  ]
  testthat::expect_true(fra_fod$broken)
  testthat::expect_identical(fra_fod$term_last_year, 2018L)
  testthat::expect_identical(fra_fod$break_year, 2019L)

  fra_tg <- comp[
    comp$polity_code == "FRA-1871-2025" &
      comp$term == "temp_grassland_netting",
  ]
  testthat::expect_false(fra_tg$broken)
  testthat::expect_identical(fra_tg$break_year, NA_integer_)
})

testthat::test_that(".luh2_national_states preserves restricted provenance across all input paths", {
  # Bug 9: wrap .luh2_national_states() output in whep_carry_access().
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  luh2_iso <- tibble::tribble(
    ~ISO3, ~Year, ~Land_Use, ~Area_Mha,
    "ESP", 1960L, "pastr",   1.2,
    "ESP", 1960L, "range",   0.8
  )
  out_pub <- whep:::.luh2_national_states(
    c("pastr", "range"),
    luh2_data = luh2_iso
  )
  testthat::expect_identical(whep::whep_data_access(out_pub), "unknown")

  out_iso_r <- whep:::.luh2_national_states(
    c("pastr", "range"),
    luh2_data = whep::whep_carry_access(luh2_iso, tag)
  )
  testthat::expect_identical(whep::whep_data_access(out_iso_r), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(out_iso_r),
    class = "whep_restricted_publish"
  )

  luh2_pol <- tibble::tribble(
    ~polity_code,    ~Year, ~Land_Use, ~Area_Mha,
    "ESP-1939-2025", 1960L, "pastr",   1.2,
    "ESP-1939-2025", 1960L, "range",   0.8
  ) |>
    whep::whep_carry_access(tag)
  out_pol_r <- whep:::.luh2_national_states(
    c("pastr", "range"),
    luh2_data = luh2_pol
  )
  testthat::expect_identical(whep::whep_data_access(out_pol_r), "restricted")

  # Reader-loaded restricted luh2-areas pin (luh2_data = NULL).
  out_pin_r <- testthat::with_mocked_bindings(
    whep:::.luh2_national_states(c("pastr", "range")),
    .read_input = function(name, ...) whep::whep_carry_access(luh2_iso, tag),
    .package = "whep"
  )
  testthat::expect_identical(whep::whep_data_access(out_pin_r), "restricted")
})

testthat::test_that(".fao_temp_meadows_ha normalizes unit case and spacing via .rl_unit_key", {
  # Bug 10: "1000 HA" / "1000  Ha" must be retained alongside "1000 ha"/"1000ha",
  # while non-matching units like "ha" are still excluded.
  fao_units <- tibble::tribble(
    ~"Area Code", ~"Item Code", ~Element, ~Unit,       ~Year, ~Value, ~Flag,
    2L,           6633L,        "Area",   "1000 HA",   2018L, 1.5,    "A",
    2L,           6633L,        "Area",   "1000  Ha",  2019L, 2.0,    "A",
    2L,           6633L,        "Area",   "1000ha",    2020L, 2.5,    "A",
    2L,           6633L,        "Area",   "ha",        2021L, 9.0,    "A"
  )
  out <- testthat::with_mocked_bindings(
    whep:::.fao_temp_meadows_ha(official_only = TRUE),
    .fetch_fao_rl = function(...) fao_units,
    .package = "whep"
  )
  out <- out[order(year)]
  testthat::expect_identical(out$year, c(2018L, 2019L, 2020L))
  testthat::expect_equal(out$temp_grassland_ha, c(1500, 2000, 2500))
})
