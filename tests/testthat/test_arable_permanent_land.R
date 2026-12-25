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
