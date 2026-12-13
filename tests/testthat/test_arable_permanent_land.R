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
  out <- whep::get_arable_permanent_land(
    years = 2010L,
    data = .rl_raw_fixture()
  )

  pointblank::expect_col_exists(
    out,
    c("area_code", "year", "arable_ha", "permanent_ha", "cropland_ha")
  )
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

.coverage_by_year <- function(res, area) {
  res |>
    dplyr::filter(area_code == area) |>
    dplyr::distinct(year, fodder_coverage) |>
    dplyr::arrange(year)
}

testthat::test_that("fodder_coverage marks the years after fodder stops", {
  res <- .fodder_break_extension()

  pointblank::expect_col_vals_in_set(
    res,
    fodder_coverage,
    c("reported", "lapsed", "not_reported")
  )
  pointblank::expect_col_vals_not_null(res, fodder_coverage)
  testthat::expect_equal(
    .coverage_by_year(res, 10L)$fodder_coverage,
    c("reported", "reported", "lapsed", "lapsed")
  )
  # One label per country-year: every row of a country-year agrees.
  testthat::expect_equal(
    nrow(dplyr::distinct(res, area_code, year, fodder_coverage)),
    nrow(dplyr::distinct(res, area_code, year))
  )
  testthat::expect_equal(
    .coverage_by_year(res, 20L)$fodder_coverage,
    "not_reported"
  )
  # A perennial-only country-year has no fodder input either.
  testthat::expect_equal(
    .coverage_by_year(res, 127L)$fodder_coverage,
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
    .coverage_by_year(carried, 10L)$fodder_coverage,
    c("reported", "reported", "lapsed", "lapsed")
  )
  dropped <- .fodder_break_extension(fodder_gap = "drop")
  testthat::expect_false(any(dropped$item_cbs_code == 2003L))
  testthat::expect_equal(
    .coverage_by_year(dropped, 10L)$fodder_coverage,
    c("reported", "reported", "lapsed", "lapsed")
  )
})

testthat::test_that("the default leaves the reconciled numbers unchanged", {
  res <- .fodder_break_extension()
  # 2020: fodder gone, wheat alone reconciles to the whole 1200 ha -- the
  # break itself, which this PR announces and does not move.
  wheat <- res |> dplyr::filter(area_code == 10L, item_cbs_code == 2511L)
  testthat::expect_equal(wheat$impact_u, c(1080, 1080, 1200, 1200))
})

testthat::test_that("check_series_jumps sees the fodder break with dropouts", {
  res <- .fodder_break_extension() |>
    dplyr::filter(!is.na(item_cbs_code))
  quiet <- whep::check_series_jumps(
    res,
    impact_u,
    .by = c("area_code", "item_cbs_code"),
    verbose = FALSE
  )
  testthat::expect_equal(nrow(quiet), 0L)

  flags <- whep::check_series_jumps(
    res,
    impact_u,
    .by = c("area_code", "item_cbs_code"),
    dropouts = "area_code",
    verbose = FALSE
  )
  # Only the fodder series: countries 20 and 30 end with the panel of their
  # own, which is not a composition change.
  testthat::expect_equal(flags$area_code, 10L)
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
  code <- whep:::.luh2_bridge_iso3c(
    data.table::data.table(iso3c = "ESP")
  )$area_code
  tibble::tibble(
    area_code = code,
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


testthat::test_that(".luh2_bridge_iso3c is year-aware and conserves pre-split SSD under un-fold (#680)", {
  skip_if_not_installed("withr")
  withr::local_options(whep.unfold_predecessor_bucket = "all")

  # With a year column: SDN and SSD both land on 206 through 2011, then split
  # onto 276 and 277 from 2012 onward.
  dated <- data.table::data.table(
    iso3c = c("SDN", "SSD", "SDN", "SSD"),
    year = c(2011L, 2011L, 2012L, 2012L),
    Area_Mha = c(20, 5, 20, 5)
  )
  res <- suppressWarnings(whep:::.luh2_bridge_iso3c(dated))
  res <- res[order(res$year, res$iso3c), ]
  testthat::expect_equal(res$area_code, c(206L, 206L, 276L, 277L))

  # Without a year column (e.g. SPAM in .ryr_spam_totals): maps to live areas.
  undated <- data.table::data.table(iso3c = c("SDN", "SSD"))
  res_live <- suppressWarnings(whep:::.luh2_bridge_iso3c(undated))
  testthat::expect_equal(
    res_live$area_code[match(c("SDN", "SSD"), res_live$iso3c)],
    c(276L, 277L)
  )
})

# ---- Native polity_code-only path & parity (Policy 11, whep#1674) -----------

testthat::test_that("get_arable_permanent_land runs natively on polity_code with zero area_code and exact parity", {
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
  testthat::expect_true("polity_code" %in% names(res_pol))
  testthat::expect_equal(res_pol, dplyr::select(res_leg, -"area_code"))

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
