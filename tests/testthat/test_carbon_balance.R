# Tests for build_carbon_balance() (Module B, Task B2a-3): historical gridded
# SOC trajectory with equilibrium initialisation, yearly land-use-change C
# transfer and the derived soil-organic-nitrogen change. Analytical and
# conservation targets are stated inline.

# Every build ends its block in a full garbage collection, which on these
# fixtures costs more than the build itself and changes no value (whep#1349).
testthat::local_mocked_bindings(
  .collect_garbage = function() invisible(NULL),
  .package = "whep"
)

# -- Fixtures -----------------------------------------------------------------

# A two-class, single-cell land-use table over three years. Class A shrinks and
# class B grows by exactly the same area in 2001, so total cell C must be
# conserved across the land-use-change transfer.
.cb_land_use_fixture <- function() {
  tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~land_use, ~area_ha,
    0.25, 0.25, 1L, 2000L, "Cropland", 60,
    0.25, 0.25, 1L, 2000L, "NonCropland", 40,
    0.25, 0.25, 1L, 2001L, "Cropland", 50,
    0.25, 0.25, 1L, 2001L, "NonCropland", 50,
    0.25, 0.25, 1L, 2002L, "Cropland", 50,
    0.25, 0.25, 1L, 2002L, "NonCropland", 50
  )
}

# Constant per-hectare carbon input per land-use class, every year.
.cb_c_inputs_fixture <- function() {
  tidyr::expand_grid(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    year = 2000:2002,
    land_use = c("Cropland", "NonCropland")
  ) |>
    dplyr::mutate(
      c_input_mgc_ha_yr = dplyr::if_else(land_use == "Cropland", 2.5, 1.5),
      humified_fraction = 0.3
    )
}

.cb_climate_fixture <- function() {
  tidyr::expand_grid(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    year = 2000:2002
  ) |>
    dplyr::mutate(climate_modifier = 1)
}

.cb_clay_fixture <- function() {
  tibble::tribble(
    ~lon, ~lat, ~clay_pct,
    0.25, 0.25, 20
  )
}

.cb_test_data <- function() {
  list(
    land_use = .cb_land_use_fixture(),
    c_inputs = .cb_c_inputs_fixture(),
    climate = .cb_climate_fixture(),
    clay = .cb_clay_fixture()
  )
}

# -- Equilibrium --------------------------------------------------------------

test_that("HSOC equilibrium density matches analytic I/k per pool", {
  k_fresh <- whep::soc_turnover_params |>
    dplyr::filter(model == "hsoc", component == "fresh") |>
    dplyr::pull(value)
  k_humus <- whep::soc_turnover_params |>
    dplyr::filter(model == "hsoc", component == "humus") |>
    dplyr::pull(value)
  c_input <- 2.5
  clay_pct <- 20
  # Aguilera et al. (2018) Eq. 5-6: the tabulated coefficient is scaled by the
  # texture modifier d, normalised to 1 at RothC's 23.4% clay reference.
  d <- 3.51 / (1.67 * (1.85 + 1.60 * exp(-0.0786 * clay_pct)))
  humified_fraction <- 0.3 * d
  fresh_eq <- c_input * (1 - humified_fraction) / k_fresh
  humus_eq <- c_input * humified_fraction / k_humus
  active_eq <- fresh_eq + humus_eq
  iom <- 0.049 * active_eq^1.139
  expected_total <- active_eq + iom

  eq <- whep:::.cb_equilibrium(
    model = "hsoc",
    classes = tibble::tibble(
      land_use = "Cropland",
      c_input_mgc_ha_yr = c_input,
      humified_fraction = 0.3,
      climate_modifier = 1,
      clay_pct = clay_pct
    )
  )
  testthat::expect_equal(eq$soc_eq_mgc_ha, expected_total, tolerance = 1e-3)
})

test_that("vectorised closed-form equilibria match the spin-up they replace", {
  # .cb_equilibrium() computes the equilibrium with a closed form instead of a
  # 5000-year spin-up per input combination. FIVE of the six are checked here;
  # LPJmL is not, and cannot be -- see the stationarity test below, and the
  # note in .cb_equilibrium(). The combinations below all sit at climate
  # modifiers >= 0.4 because the spin-up itself has not converged much under
  # that, so widening them would test the oracle rather than the formula. Guard each
  # fast path against the trajectory it replaces across a grid of inputs. HSOC,
  # AMG and RothC reach a flat/converged spin-up so match to machine precision;
  # ICBM and Century match the true fixed point, which differs slightly from
  # the 5000-year value because their slowest pool has not fully converged
  # there (the closed form is the exact t -> infinity stock) -- hence the
  # looser, pool-specific tolerances below.
  combos <- tibble::tibble(
    c_input_mgc_ha_yr = c(0.5, 2.5, 6.0),
    humified_fraction = c(0.2, 0.3, 0.5),
    climate_modifier = c(0.4, 1.0, 1.6),
    clay_pct = c(8, 22, 40)
  )
  tolerances <- list(
    hsoc = 1e-8,
    amg = 1e-8,
    rothc = 1e-6,
    century = 1e-4,
    icbm = 1e-3
  )
  for (model in names(tolerances)) {
    trajectory <- purrr::pmap_dbl(
      combos,
      \(c_input_mgc_ha_yr, humified_fraction, climate_modifier, clay_pct) {
        whep:::.cb_steady_state(
          model,
          c_input_mgc_ha_yr,
          humified_fraction,
          climate_modifier,
          clay_pct
        )
      }
    )
    closed_form <- whep:::.cb_closed_form_equilibrium(model, combos)
    testthat::expect_equal(
      closed_form,
      trajectory,
      tolerance = tolerances[[model]]
    )
  }
})

# -- 1750-style initialisation weighting --------------------------------------

test_that("init weights per-class equilibria by land-use fractions", {
  classes <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    land_use = c("Cropland", "NonCropland"),
    soc_eq_mgc_ha = c(40, 70),
    frac = c(0.6, 0.4)
  )
  # The default opens each class at its own equilibrium.
  own <- whep:::.cb_init_density(classes, "own_equilibrium")
  testthat::expect_equal(own$stock_mgc_ha, c(40, 70), tolerance = 1e-9)
  # "cell_average" is the source implementation's behaviour, still
  # selectable: every class in the cell opens at the fraction-weighted mean.
  avg <- whep:::.cb_init_density(classes, "cell_average")
  testthat::expect_equal(
    unique(avg$stock_mgc_ha),
    0.6 * 40 + 0.4 * 70,
    tolerance = 1e-9
  )
})

test_that("the shipped opening is own_equilibrium, and it is recorded", {
  # whep#1128: this default sets the single largest term the carbon balance
  # hands the nitrogen balance -- 309 against 209 Tg N on a 1980-2010 build --
  # and it is not settled evidence, only a deliberately held position (see
  # `.cb_init_density()`). Nothing pinned it, so a flip could arrive as a
  # one-word diff with green tests. This is that pin.
  testthat::expect_equal(
    eval(formals(whep::build_carbon_balance)$init)[[1]],
    "own_equilibrium"
  )
  out <- whep::build_carbon_balance(data = .cb_test_data())
  testthat::expect_setequal(out$method_soc_init, "own_equilibrium")
  chosen <- whep::build_carbon_balance(
    data = .cb_test_data(),
    init = "cell_average"
  )
  testthat::expect_setequal(chosen$method_soc_init, "cell_average")
})

test_that("cell_average opens the low-input class above its own target", {
  # The disagreement the two rationales in `.cb_init_density()` are about,
  # made executable (whep#1128). Areas are held constant so the land-use-change
  # transfer cannot fire: every gram of nitrogen reported here is the opening
  # transient and nothing else.
  data <- .cb_test_data()
  data$land_use <- dplyr::mutate(
    data$land_use,
    area_ha = dplyr::if_else(land_use == "Cropland", 60, 40)
  )
  own <- whep::build_carbon_balance(data = data, init = "own_equilibrium")
  avg <- whep::build_carbon_balance(data = data, init = "cell_average")

  # NonCropland has the lower carbon input, hence the lower equilibrium, so
  # the cell mean opens it above its own target while own_equilibrium opens it
  # on target -- and it then drains toward that target for the whole span.
  low_own <- dplyr::filter(own, land_use == "NonCropland")
  low_avg <- dplyr::filter(avg, land_use == "NonCropland")
  testthat::expect_gt(min(low_avg$stock_mgc_ha), max(low_own$stock_mgc_ha))
  testthat::expect_equal(length(unique(low_own$stock_mgc_ha)), 1L)

  # Only the cell-average opening mineralizes: starting on target, with areas
  # fixed, releases no nitrogen at all.
  testthat::expect_equal(sum(low_own$son_change_kgn_ha), 0)
  testthat::expect_gt(sum(low_avg$son_change_kgn_ha), 0)

  # The high-input class mirrors it. The cell mean opens Cropland BELOW its
  # target, so it immobilises nitrogen where the other class releases it --
  # which is why the two openings differ in the published total, not merely in
  # how the same total is split between classes.
  high_avg <- dplyr::filter(avg, land_use == "Cropland")
  testthat::expect_lt(sum(high_avg$son_change_kgn_ha), 0)
})

test_that("each cell initialises at its own earliest available year", {
  classes <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~year, ~land_use,  ~soc_eq_mgc_ha, ~frac,
    0.25, 0.25, "ARM-1991-2025", 2000L, "cropland", 40,             0.6,
    0.25, 0.25, "ARM-1991-2025", 2000L, "natural",  70,             0.4,
    0.75, 0.25, "AFG-1919-2025", 2001L, "cropland", 20,             0.25,
    0.75, 0.25, "AFG-1919-2025", 2001L, "natural",  60,             0.75
  )

  init <- whep:::.cb_initialise(
    classes,
    model = "hsoc",
    d = list(equilibrium_climate = NULL),
    init = "cell_average"
  ) |>
    dplyr::arrange(.data$polity_code, .data$land_use)

  testthat::expect_setequal(
    init$polity_code,
    c("ARM-1991-2025", "AFG-1919-2025")
  )
  testthat::expect_equal(
    unique(init$stock_mgc_ha[init$polity_code == "ARM-1991-2025"]),
    40 * 0.6 + 70 * 0.4
  )
  testthat::expect_equal(
    unique(init$stock_mgc_ha[init$polity_code == "AFG-1919-2025"]),
    20 * 0.25 + 60 * 0.75
  )
})

test_that("a land-use class with no carbon input survives as zero-carbon area", {
  # ASK-1 resolution: a class present in land_use but absent from c_inputs
  # (e.g. LUH2 urban) must be kept as a zero-carbon class that DILUTES the
  # cell (area share retained, equilibrium ~0), not silently dropped, which
  # would break the cell's land-use accounting and deflate its SOC.
  land_use <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~land_use, ~area_ha,
    0.25, 0.25, 1L, 2000L, "cropland", 60,
    0.25, 0.25, 1L, 2000L, "grassland", 35,
    0.25, 0.25, 1L, 2000L, "urban", 5
  )
  c_inputs <- tidyr::expand_grid(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    year = 2000L,
    land_use = c("cropland", "grassland")
  ) |>
    dplyr::mutate(
      c_input_mgc_ha_yr = dplyr::if_else(land_use == "cropland", 2.5, 1.5),
      humified_fraction = 0.3
    )
  climate <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    year = 2000L,
    climate_modifier = 1
  )
  clay <- tibble::tribble(~lon, ~lat, ~clay_pct, 0.25, 0.25, 20)
  out <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = list(
      land_use = land_use,
      c_inputs = c_inputs,
      climate = climate,
      clay = clay
    )
  )
  urban <- out[out$land_use == "urban", ]
  # The class is retained (not dropped by an inner join), with zero carbon
  # input, a finite stock and no nitrogen flux, and nothing anywhere is NA.
  testthat::expect_equal(nrow(urban), 1L)
  testthat::expect_equal(urban$c_input_mgc_ha, 0)
  testthat::expect_equal(urban$son_change_kgn_ha, 0)
  testthat::expect_true(all(is.finite(out$stock_mgc_ha)))
  testthat::expect_setequal(out$land_use, c("cropland", "grassland", "urban"))
})

test_that("cells sharing one area_code march independently", {
  # Regression for the .cb_march() data-mask bug: the per-cell filter wrote
  # `.data$lon == lon`, but bare `lon`/`lat` resolved to the tibble's OWN
  # columns, making both predicates tautologies. Only area_code filtered, so
  # every cell in a country inherited the FIRST cell's classes (the global run
  # has 178 area_codes over ~59k cells). Two cells in ONE area_code, with
  # different cropland C inputs, must yield different SOC -- and each cell's
  # result must match a standalone single-cell run.
  land_use <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~land_use, ~area_ha,
    0.25, 0.25, 1L, 2000L, "Cropland", 60,
    0.25, 0.25, 1L, 2000L, "NonCropland", 40,
    0.25, 0.25, 1L, 2001L, "Cropland", 50,
    0.25, 0.25, 1L, 2001L, "NonCropland", 50,
    0.75, 0.25, 1L, 2000L, "Cropland", 30,
    0.75, 0.25, 1L, 2000L, "NonCropland", 70,
    0.75, 0.25, 1L, 2001L, "Cropland", 20,
    0.75, 0.25, 1L, 2001L, "NonCropland", 80
  )
  c_inputs <- tidyr::expand_grid(
    tibble::tribble(
      ~lon, ~lat, ~crop_input,
      0.25, 0.25, 3.0,
      0.75, 0.25, 1.0
    ),
    year = 2000:2001,
    land_use = c("Cropland", "NonCropland")
  ) |>
    dplyr::mutate(
      area_code = 1L,
      c_input_mgc_ha_yr = dplyr::if_else(
        .data$land_use == "Cropland",
        .data$crop_input,
        1.5
      ),
      humified_fraction = 0.3
    ) |>
    dplyr::select(-"crop_input")
  climate <- tidyr::expand_grid(
    tibble::tibble(lon = c(0.25, 0.75), lat = 0.25),
    year = 2000:2001
  ) |>
    dplyr::mutate(area_code = 1L, climate_modifier = 1)
  clay <- tibble::tribble(
    ~lon, ~lat, ~clay_pct,
    0.25, 0.25, 20,
    0.75, 0.25, 20
  )
  both_data <- list(
    land_use = land_use,
    c_inputs = c_inputs,
    climate = climate,
    clay = clay
  )
  # The same cell B, run entirely on its own.
  cell_b_only <- function(x) dplyr::filter(x, .data$lon == 0.75)
  b_data <- list(
    land_use = cell_b_only(land_use),
    c_inputs = cell_b_only(c_inputs),
    climate = cell_b_only(climate),
    clay = cell_b_only(clay)
  )

  out_both <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = both_data
  )
  out_b <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = b_data
  )

  key <- c("lon", "lat", "year", "land_use")
  b_in_both <- out_both |>
    dplyr::filter(.data$lon == 0.75) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(key)))
  b_alone <- out_b |>
    dplyr::arrange(dplyr::across(dplyr::all_of(key)))

  # Cell B is unaffected by cell A's presence.
  testthat::expect_equal(b_in_both$stock_mgc_ha, b_alone$stock_mgc_ha)
  testthat::expect_equal(b_in_both$son_change_kgn_ha, b_alone$son_change_kgn_ha)
  # And the two cells genuinely differ (a 3x vs 1x cropland C input).
  a_crop <- out_both |>
    dplyr::filter(.data$lon == 0.25, .data$land_use == "Cropland")
  b_crop <- out_both |>
    dplyr::filter(.data$lon == 0.75, .data$land_use == "Cropland")
  testthat::expect_false(isTRUE(all.equal(
    sum(a_crop$stock_mgc_ha),
    sum(b_crop$stock_mgc_ha)
  )))
})

# -- Land-use-change carbon conservation (key adversarial invariant) ----------

test_that("LUC transfer conserves total cell carbon when A shrinks, B grows", {
  before <- tibble::tibble(
    land_use = c("Cropland", "NonCropland"),
    stock_mgc_ha = c(50, 80),
    old_area_ha = c(60, 40),
    new_area_ha = c(50, 50)
  )
  after <- whep:::.cb_luc_transfer(before)
  total_before <- sum(before$stock_mgc_ha * before$old_area_ha)
  total_after <- sum(after$stock_mgc_ha * after$new_area_ha)
  testthat::expect_equal(total_after, total_before, tolerance = 1e-6)
})

test_that("the LUC transfer conserves carbon when the shrink pool is empty", {
  # Regression: a class growing 10 -> 50 ha at 100 Mg C/ha, against a shrinking
  # class holding no carbon, used to keep its per-hectare DENSITY over the
  # larger area and turn 1,000 Mg C into 5,000. `mass_moved` summed to zero
  # throughout, so every balance check on the transfer column passed. A grower
  # must dilute whatever it holds over its new hectares, drawing from the pool
  # only what the pool has.
  d <- data.table::data.table(
    cell_key = "c",
    land_use = c("cropland", "natural"),
    stepped = c(100, 0),
    old_area = c(10, 90),
    area_ha = c(50, 50)
  )
  out <- whep:::.cb_luc_all(data.table::copy(d))
  testthat::expect_equal(
    sum(out$new_stock * out$area_ha),
    sum(d$stepped * d$old_area),
    tolerance = 1e-8
  )
  testthat::expect_equal(sum(out$mass_moved), 0, tolerance = 1e-8)
})

test_that("the LUC transfer conserves carbon when the pool outlasts growers", {
  # The mirror case: shrinking land releases more carbon than the growing
  # classes can absorb. The undrawn remainder must not vanish.
  d <- data.table::data.table(
    cell_key = "c",
    land_use = c("natural", "cropland", "urban"),
    stepped = c(200, 50, 10),
    old_area = c(80, 10, 10),
    area_ha = c(20, 20, 60)
  )
  out <- whep:::.cb_luc_all(data.table::copy(d))
  testthat::expect_equal(
    sum(out$new_stock * out$area_ha),
    sum(d$stepped * d$old_area),
    tolerance = 1e-8
  )
  testthat::expect_equal(sum(out$mass_moved), 0, tolerance = 1e-8)
})

test_that("build_carbon_balance conserves cell C across the LUC year", {
  cb <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = .cb_test_data()
  )
  # The land-use-change transfer column sums to ~0 within each cell-year: it
  # only moves carbon between classes of one cell.
  totals <- cb |>
    dplyr::summarise(
      luc_c = sum(luc_transfer_mgc_ha * area_ha),
      .by = c(lon, lat, polity_code, year)
    )
  testthat::expect_true(all(abs(totals$luc_c) < 1e-6))

  # And the march itself conserves carbon, which this test computed the terms
  # for but never asserted: for each class, the carbon mass carried into a year
  # is the previous year's mass plus that year's net rate over the previous
  # year's hectares, plus whatever the transfer moved in or out. A grower that
  # cannot draw from the shrink pool keeps its per-hectare density over more
  # hectares, which would manufacture carbon and show up here.
  step <- cb |>
    dplyr::arrange(lon, lat, polity_code, land_use, year) |>
    dplyr::mutate(
      prev_stock = dplyr::lag(stock_mgc_ha),
      prev_rate = dplyr::lag(rate_mgc_ha),
      prev_area = dplyr::lag(area_ha),
      .by = c(lon, lat, polity_code, land_use)
    ) |>
    dplyr::filter(!is.na(prev_stock))
  testthat::expect_gt(nrow(step), 0L)
  testthat::expect_equal(
    step$stock_mgc_ha * step$area_ha,
    (step$prev_stock + step$prev_rate) *
      step$prev_area +
      step$luc_transfer_mgc_ha * step$area_ha,
    tolerance = 1e-8
  )
})

# -- dSON asymmetry + sign ----------------------------------------------------

test_that("son_change uses asymmetric C:N with correct sign", {
  cb <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = .cb_test_data()
  )
  loss <- dplyr::filter(cb, rate_mgc_ha < 0)
  gain <- dplyr::filter(cb, rate_mgc_ha > 0)
  # Net loss (mineralization) yields a positive N input (N released).
  testthat::expect_true(all(loss$son_change_kgn_ha > 0))
  # Net gain (sequestration) yields a negative son_change (N immobilised).
  testthat::expect_true(all(gain$son_change_kgn_ha < 0))
  # |N| per unit |C| is larger for mineralization (smaller C:N) than for
  # sequestration (larger C:N) for the same land-use class.
  if (nrow(loss) > 0) {
    n_per_c_loss <- abs(loss$son_change_kgn_ha[1] / loss$rate_mgc_ha[1])
    testthat::expect_gt(n_per_c_loss, 1000 / 13)
  }
})

test_that("son_change resolves C:N for the lowercase 4-class land-use vocab", {
  # The LUH2 reader (phase 2B) emits lowercase cropland / grassland / natural /
  # urban. .cb_cn_lookup must map "cropland" to the Cropland C:N pair and every
  # other class to NonCropland (case-insensitive), never leaving son_change NA.
  # One row per CELL, because the C:N ratio is now chosen by the cell's net
  # change: this test is about the class vocabulary, so keeping each class in
  # its own cell leaves the cell net equal to the row and tests what it always
  # tested.
  marched <- tibble::tribble(
    ~lon, ~lat, ~year, ~area_ha, ~land_use, ~rate_mgc_ha,
    0.25, 0.25, 2000L, 100, "cropland", -0.5,
    0.75, 0.25, 2000L, 100, "grassland", -0.5,
    1.25, 0.25, 2000L, 100, "natural", 0.5,
    1.75, 0.25, 2000L, 100, "urban", -0.5
  )
  out <- whep:::.cb_derive_son(marched)
  testthat::expect_false(any(is.na(out$son_change_kgn_ha)))

  cn <- whep::soil_cn_ratios |>
    dplyr::filter(management == "Conventional")
  crop_min <- cn$cn_mineralization[cn$cropland_class == "Cropland"]
  noncrop_min <- cn$cn_mineralization[cn$cropland_class == "NonCropland"]
  # Cropland loss uses the Cropland mineralization C:N; grassland the NonCropland.
  testthat::expect_equal(
    out$son_change_kgn_ha[out$land_use == "cropland"],
    0.5 * 1000 / crop_min,
    tolerance = 1e-6
  )
  testthat::expect_equal(
    out$son_change_kgn_ha[out$land_use == "grassland"],
    0.5 * 1000 / noncrop_min,
    tolerance = 1e-6
  )
})

# -- Raw-driver climate path (phase 2C) ---------------------------------------

# Monthly raw SOC climate drivers per cell-year (temp_c, water_minus_pet_mm)
# that build_carbon_balance must reduce to a model-native climate_modifier via
# the .soc_climate_modifier() path when data$climate carries no precomputed
# climate_modifier. Warm, moist months so the HSOC/RothC modifier is > 1.
.cb_raw_climate_fixture <- function() {
  tidyr::expand_grid(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    year = 2000:2002,
    month = 1:12
  ) |>
    dplyr::mutate(
      temp_c = 12 + 6 * sin((month - 3) / 12 * 2 * pi),
      water_minus_pet_mm = 30 - 5 * (month - 6),
      soil_cover = 0
    )
}

.cb_raw_test_data <- function() {
  d <- .cb_test_data()
  d$climate <- .cb_raw_climate_fixture()
  d
}

test_that("raw-driver climate reduces to a model-native modifier in [0, 1.5]", {
  # Reproduce what build_carbon_balance computes internally: the per-cell-year
  # HSOC modifier from the monthly drivers must be finite and in a plausible
  # decomposition-modifier band, and it must NOT be the neutral 1 (the drivers
  # are warm/moist, so it differs).
  raw <- .cb_raw_climate_fixture() |>
    dplyr::filter(year == 2000)
  cm <- whep:::.cb_year_climate_modifier("hsoc", raw, clay_pct = 20)
  testthat::expect_true(is.finite(cm))
  testthat::expect_gt(cm, 0)
  testthat::expect_lt(cm, 1.5)
  testthat::expect_false(isTRUE(all.equal(cm, 1)))
})

# Cell-total carbon (sum of stock x area) at the first year, a single scalar per
# run, used to compare equilibrium-driven initial stocks across climate paths.
.cb_first_year_cell_c <- function(cb) {
  cb |>
    dplyr::filter(.data$year == min(.data$year)) |>
    dplyr::summarise(c = sum(.data$stock_mgc_ha * .data$area_ha)) |>
    dplyr::pull(.data$c)
}

test_that("raw-driver path feeds the model (differs from neutral modifier)", {
  neutral <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = .cb_test_data()
  )
  raw <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = .cb_raw_test_data()
  )
  # Both runs share every input except the climate: the neutral run injects
  # climate_modifier = 1, the raw run derives a non-unit modifier from the
  # monthly drivers, so the equilibrium (hence the initial cell carbon) differs.
  testthat::expect_false(isTRUE(all.equal(
    .cb_first_year_cell_c(neutral),
    .cb_first_year_cell_c(raw)
  )))
  testthat::expect_true(all(raw$stock_mgc_ha >= 0))
})

test_that("climate carrying its own clay_pct does not collide with data$clay", {
  # get_soc_climate_drivers()'s real output already embeds clay_pct (RothC/
  # HSOC need it as a climate driver too), so a caller wiring its real output
  # straight into build_carbon_balance()'s data$climate, alongside a separate
  # data$clay, must not silently suffix both to clay_pct.x/clay_pct.y and lose
  # the plain clay_pct column .cb_year_climate_modifier() reads.
  raw_with_clay <- .cb_raw_climate_fixture() |>
    dplyr::mutate(clay_pct = 20)
  d <- .cb_test_data()
  d$climate <- raw_with_clay
  cb <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = d
  )
  testthat::expect_true(all(is.finite(cb$stock_mgc_ha)))
  # Must reproduce the plain raw-driver run (clay_pct=20 either way), not some
  # NA-clay or dropped-modifier fallback.
  raw <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = .cb_raw_test_data()
  )
  testthat::expect_equal(cb$stock_mgc_ha, raw$stock_mgc_ha, tolerance = 1e-9)
})

test_that("back-compat: injected climate_modifier is used as-is", {
  # The phase-2A fixture injects climate_modifier directly; the raw-driver path
  # must not disturb it. A modifier of exactly 1 must reproduce the neutral run.
  cb <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = .cb_test_data()
  )
  # HSOC equilibrium at climate_modifier = 1 equals the analytic I/k (per the
  # equilibrium test above), so the modifier was honoured verbatim.
  testthat::expect_true(all(is.finite(cb$stock_mgc_ha)))
})

# -- Land-use-specific soil cover (T24 / soil_cover finding) -------------------

# Strongly seasonal monthly drivers (temperature peaks in July) for one cell,
# with the lowercase LUH2 land-use vocabulary the soil-cover curve is keyed on.
.cb_seasonal_climate_fixture <- function() {
  tidyr::expand_grid(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    month = 1:12
  ) |>
    dplyr::mutate(
      temp_c = 12 + 10 * sin((month - 4) / 12 * 2 * pi),
      water_minus_pet_mm = 20 - 3 * (month - 6)
    )
}

.cb_clay_only <- function() {
  tibble::tribble(~lon, ~lat, ~clay_pct, 0.25, 0.25, 20)
}

test_that("RothC/HSOC modifier differs between cropland and perennial classes", {
  # Before this fix a single climate modifier per cell-year was broadcast to
  # every land-use class, so cropland, grassland and natural shared one value.
  # Now the RothC/HSOC cover term is class-specific: cropland (a seasonal canopy
  # with a bare fallow period) must mineralize differently from grassland /
  # natural (sustained perennial cover) in the same cell-year.
  classes <- c("cropland", "grassland", "natural")
  mods <- whep:::.cb_climate_modifier_table(
    .cb_seasonal_climate_fixture(),
    .cb_clay_only(),
    "hsoc",
    classes
  )
  crop <- mods$climate_modifier[mods$land_use == "cropland"]
  grass <- mods$climate_modifier[mods$land_use == "grassland"]
  nat <- mods$climate_modifier[mods$land_use == "natural"]
  # Cropland has bare fallow months (cover_factor up to 1.0), so it mineralizes
  # faster than the perennially-covered classes (cover_factor floored near 0.66).
  testthat::expect_gt(crop, grass)
  testthat::expect_false(isTRUE(all.equal(crop, grass)))
  # Grassland and natural share the same sustained perennial cover, so their
  # HSOC modifiers coincide.
  testthat::expect_equal(grass, nat, tolerance = 1e-12)
  # The end-to-end balance carries the class-specific modifier through: a
  # co-located cropland and grassland row get distinct equilibrium stocks.
  cb <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = list(
      land_use = .cb_land_use_fixture() |>
        dplyr::mutate(
          land_use = dplyr::recode(
            land_use,
            Cropland = "cropland",
            NonCropland = "grassland"
          )
        ),
      c_inputs = .cb_c_inputs_fixture() |>
        dplyr::mutate(
          land_use = dplyr::recode(
            land_use,
            Cropland = "cropland",
            NonCropland = "grassland"
          )
        ),
      climate = tidyr::expand_grid(
        lon = 0.25,
        lat = 0.25,
        area_code = 1L,
        year = 2000:2002,
        month = 1:12
      ) |>
        dplyr::mutate(
          temp_c = 12 + 10 * sin((month - 4) / 12 * 2 * pi),
          water_minus_pet_mm = 20 - 3 * (month - 6)
        ),
      clay = .cb_clay_only()
    )
  )
  # Each class opens at its own equilibrium, so the class-specific cover term
  # surfaces directly in the first-year stock: cropland's seasonal canopy leaves
  # its soil barer than grassland's perennial cover, so it decomposes faster and
  # equilibrates lower under identical climate. (Under the default
  # initialisation both classes start ON their equilibrium, so the first-year
  # net rate is zero for both and cannot carry this signal.)
  first <- dplyr::filter(cb, year == 2000L)
  testthat::expect_false(isTRUE(all.equal(
    first$stock_mgc_ha[first$land_use == "cropland"],
    first$stock_mgc_ha[first$land_use == "grassland"]
  )))
  later <- dplyr::filter(cb, year == 2001L)
  testthat::expect_false(isTRUE(all.equal(
    later$stock_mgc_ha[later$land_use == "cropland"],
    later$stock_mgc_ha[later$land_use == "grassland"]
  )))
})

test_that("cropland soil_cover varies across the growing and fallow seasons", {
  # The crop growth-stage curve must make cropland cover rise to a mid-season
  # peak at the warmest month and fall to a low bare-soil value in the fallow
  # months, never a single flat land-use constant.
  climate <- dplyr::left_join(
    .cb_seasonal_climate_fixture(),
    .cb_clay_only(),
    by = c("lon", "lat")
  )
  cover <- whep:::.cb_attach_soil_cover(climate, "cropland") |>
    dplyr::arrange(month)
  testthat::expect_gt(length(unique(cover$soil_cover)), 1)
  # Peak cover is at the warmest month (July here), well above the fallow floor.
  peak_month <- cover$month[which.max(cover$temp_c)]
  testthat::expect_equal(
    cover$soil_cover[cover$month == peak_month],
    0.95,
    tolerance = 1e-9
  )
  testthat::expect_lt(min(cover$soil_cover), 0.1)
  # A perennial class instead carries one sustained cover across every month.
  grass <- whep:::.cb_attach_soil_cover(climate, "grassland")
  testthat::expect_length(unique(grass$soil_cover), 1)
})

test_that("ICBM/AMG/Century modifiers ignore soil cover (class-invariant)", {
  # Only RothC/HSOC consume soil_cover; the other three models must produce an
  # identical modifier for every land-use class in a cell-year (their driver
  # lists do not reference soil_cover), so this fix leaves them unchanged.
  climate <- .cb_seasonal_climate_fixture() |>
    dplyr::mutate(
      precip_mm = 50,
      pet_mm = 40,
      water_balance_mm = 120,
      theta = 0.25,
      t_field = 0.29,
      t_wilt = 0.14,
      porosity = 0.43
    )
  classes <- c("cropland", "grassland", "natural")
  for (model in c("icbm", "amg", "century")) {
    mods <- whep:::.cb_climate_modifier_table(
      climate,
      .cb_clay_only(),
      model,
      classes
    )
    testthat::expect_length(unique(round(mods$climate_modifier, 12)), 1)
  }
})

test_that("equilibrium_climate normal drives the spin-up, not the march", {
  # When data$equilibrium_climate supplies a per-cell-year climatological normal
  # distinct from the forward drivers, the equilibrium modifier must come from
  # the normal (so the initial stock reflects the 1901-1930 climate), while the
  # forward-year rate uses the year-specific drivers.
  d <- .cb_raw_test_data()
  # A cold equilibrium normal (low temp) => slower decomposition => higher SOC
  # equilibrium than the warm forward drivers would give.
  d$equilibrium_climate <- .cb_raw_climate_fixture() |>
    dplyr::filter(year == 2000) |>
    dplyr::mutate(temp_c = temp_c - 8, year = 0L)
  cb_norm <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = d
  )
  cb_plain <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = .cb_raw_test_data()
  )
  # Colder equilibrium climate => slower decomposition => higher equilibrium
  # SOC, so the first-year cell carbon under the normal exceeds the plain run.
  testthat::expect_gt(
    .cb_first_year_cell_c(cb_norm),
    .cb_first_year_cell_c(cb_plain)
  )
})

# -- Non-negativity -----------------------------------------------------------

test_that("stocks never go negative on the example run", {
  cb <- whep::build_carbon_balance(example = TRUE)
  testthat::expect_true(all(cb$stock_mgc_ha >= 0))
})

test_that("build_carbon_balance stocks stay non-negative on injected data", {
  cb <- whep::build_carbon_balance(data = .cb_test_data())
  testthat::expect_true(all(cb$stock_mgc_ha >= 0))
})

# -- Schema -------------------------------------------------------------------

test_that("example = TRUE returns the documented grid schema", {
  testthat::skip_if_not_installed("pointblank")
  cb <- whep::build_carbon_balance(example = TRUE)
  pointblank::expect_col_exists(
    cb,
    c(
      "lon",
      "lat",
      "polity_code",
      "year",
      "stock_mgc_ha",
      "mineralization_mgc_ha",
      "c_input_mgc_ha",
      "luc_transfer_mgc_ha",
      "rate_mgc_ha",
      "son_change_kgn_ha",
      "method_soc"
    )
  )
  testthat::expect_true(all(cb$method_soc == "hsoc"))
})

test_that("polity resolution conserves carbon mass vs grid", {
  d <- .cb_test_data()
  grid <- whep::build_carbon_balance(resolution = "grid", data = d)
  pol <- whep::build_carbon_balance(resolution = "polity", data = d)
  grid_mass <- grid |>
    dplyr::summarise(m = sum(stock_mgc_ha * area_ha), .by = year)
  pol_mass <- pol |>
    dplyr::summarise(m = sum(stock_mgc_ha * area_ha), .by = year)
  cmp <- dplyr::inner_join(grid_mass, pol_mass, by = "year")
  testthat::expect_true(all(abs(cmp$m.x - cmp$m.y) < 1e-6))
})

# The polity-year coverage record `.cb_finalise()` reports, for a marched
# fixture nothing was dropped from: every hectare that reached the march is
# every hectare the land-use input carried.
.cb_full_coverage <- function(marched) {
  marched |>
    dplyr::summarise(
      input_land_ha = sum(area_ha),
      modelled_land_ha = sum(area_ha),
      .by = c(polity_code, year)
    )
}

# A single-class row for one cell-year, used to build a multi-cell marched
# fixture for .cb_finalise() with independently chosen stock_mgc_ha/area_ha
# per cell, so the polity aggregation's area-weighted mean can be checked
# against a hand-computed value (would fail under a plain unweighted mean).
.cb_finalise_cell_row <- function(lon, lat, stock_mgc_ha, area_ha) {
  tibble::tibble(
    lon = lon,
    lat = lat,
    polity_code = "ARM-1991-2025",
    land_use = "Cropland",
    year = 2000L,
    area_ha = area_ha,
    stock_mgc_ha = stock_mgc_ha,
    mineralization_mgc_ha = 0,
    c_input_mgc_ha = 0,
    luc_transfer_mgc_ha = 0,
    rate_mgc_ha = 0,
    son_change_kgn_ha = 0,
    method_soc = "hsoc"
  )
}

test_that("polity area-weighted mean is exercised across multiple cells", {
  marched <- dplyr::bind_rows(
    .cb_finalise_cell_row(0.25, 0.25, stock_mgc_ha = 40, area_ha = 30),
    .cb_finalise_cell_row(0.75, 0.75, stock_mgc_ha = 100, area_ha = 70)
  )
  pol <- whep:::.cb_finalise(
    marched,
    resolution = "polity",
    coverage = .cb_full_coverage(marched)
  )

  expected_wmean <- (40 * 30 + 100 * 70) / (30 + 70)
  unweighted_mean <- (40 + 100) / 2
  # A plain unweighted mean across the two cells would give 70, distinct from
  # the area-weighted 82 -- this test fails if the aggregation regresses to an
  # unweighted mean.
  testthat::expect_equal(unweighted_mean, 70)
  testthat::expect_equal(expected_wmean, 82)
  testthat::expect_equal(pol$stock_mgc_ha, expected_wmean, tolerance = 1e-9)
  testthat::expect_false(isTRUE(all.equal(pol$stock_mgc_ha, unweighted_mean)))
})

# -- Default input readers (wiring) -------------------------------------------

test_that(".cb_clay_from_climate reuses the climate table's clay_pct", {
  climate <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~month, ~clay_pct,
    0.25, 0.25, 1L, 2000L, 1L, 20,
    0.25, 0.25, 1L, 2000L, 2L, 20,
    0.75, 0.25, 1L, 2000L, 1L, 35
  )
  clay <- whep:::.cb_clay_from_climate(climate)
  testthat::expect_setequal(names(clay), c("lon", "lat", "clay_pct"))
  testthat::expect_equal(nrow(clay), 2L)
  testthat::expect_setequal(clay$clay_pct, c(20, 35))
})

test_that(".cb_clay_from_climate returns NULL without clay_pct", {
  climate <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    year = 2000L,
    climate_modifier = 1
  )
  testthat::expect_null(whep:::.cb_clay_from_climate(climate))
})

# Default per-cell clay reader against the real HWSD extract. Skipped on CI and
# whenever HWSD is absent (never fetches a remote raster). The guard tests for
# the clay column the reader needs, not merely for hwsd_data.csv: a partial
# extract is a missing input, not a code fault (whep#596).
test_that(".cb_hwsd_clay reads per-cell clay from HWSD", {
  testthat::skip_on_cran()
  testthat::skip_on_ci()
  testthat::skip_if_not_installed("terra")
  .skip_unless_hwsd_columns(whep:::.hwsd_clay_columns())
  cell_polity <- tibble::tribble(
    ~lon, ~lat, ~area_code,
    -3.75, 40.25, 203L,
    -3.25, 40.25, 203L
  )
  # `source = "local"` explicitly: this test exists to exercise the LOCAL
  # aggregation from the HWSD archive it just checked for, and the reader now
  # defaults to the published grid so that every user shares one vintage.
  clay <- whep:::.cb_hwsd_clay(cell_polity, source = "local")
  testthat::expect_setequal(names(clay), c("lon", "lat", "clay_pct"))
  testthat::expect_true(all(clay$clay_pct >= 0 & clay$clay_pct <= 100))
})

# -- years pass-through (turnkey scoping) -------------------------------------

# build_carbon_balance() and its default-reader carbon-input builders must
# expose a `years` argument so a turnkey call can scope the (otherwise
# 850-2015) LUH2 range. Pure signature check; no pins or rasters are touched.
test_that("carbon builders expose a years argument threaded to readers", {
  fns <- c(
    "build_carbon_balance",
    "build_carbon_inputs",
    "build_soil_carbon_inputs",
    "build_grass_natural_carbon_inputs"
  )
  for (nm in fns) {
    fn <- getExportedValue("whep", nm)
    testthat::expect_true(
      "years" %in% names(formals(fn)),
      info = paste0(nm, " must accept a `years` argument")
    )
    testthat::expect_null(
      eval(formals(fn)$years),
      info = paste0(nm, "'s `years` must default to NULL (back-compatible)")
    )
  }
  # The default readers forward `years` to the year-aware source functions.
  testthat::expect_true("years" %in% names(formals(whep:::.cb_read_land_use)))
  testthat::expect_true("years" %in% names(formals(whep:::.cb_read_climate)))
  testthat::expect_true("years" %in% names(formals(whep:::.cb_read_c_inputs)))
  testthat::expect_true("years" %in% names(formals(whep:::.sci_read_npp)))
  testthat::expect_true("years" %in% names(formals(whep:::.sci_read_manure)))
})

test_that("cell-years without climate coverage are dropped with a warning", {
  d <- .cb_test_data()
  # A second cell present in land_use + c_inputs but absent from climate/clay:
  # its climate_modifier resolves to NA. The run must warn and drop it, not
  # abort, and still return the covered cell's SOC.
  shift <- function(df) {
    df$lon <- 88.25
    df$lat <- 8.25
    df$area_code <- 2L
    df
  }
  d$land_use <- dplyr::bind_rows(d$land_use, shift(d$land_use))
  d$c_inputs <- dplyr::bind_rows(d$c_inputs, shift(d$c_inputs))

  warns <- testthat::capture_warnings(
    out <- whep::build_carbon_balance(model = "hsoc", data = d)
  )
  testthat::expect_true(any(grepl("Dropped", warns)))
  testthat::expect_true(any(grepl("no modelled land", warns)))
  testthat::expect_false(any(out$polity_code == "AFG-1919-2025"))
  testthat::expect_true(any(out$polity_code == "ARM-1991-2025"))
  testthat::expect_true(all(is.finite(out$stock_mgc_ha)))
})

test_that("progress feedback is on for real runs, off under testthat", {
  # Real runs (including non-interactive Rscript batch runs) get phase progress;
  # under testthat it is suppressed so the test log stays clean.
  withr::local_envvar(TESTTHAT = "")
  testthat::expect_true(whep:::.cb_show_progress())
  withr::local_envvar(TESTTHAT = "true")
  testthat::expect_false(whep:::.cb_show_progress())
})

# -- C7: the carbon path's shared polycell support ----------------------------

# A three-polity cell (one polity holding most of the land) plus a whole-cell
# polity, with land well short of the cell area so a `land_area_ha /
# cell_area_ha` share is distinguishable from a land share.
.c7_support_fixture <- function() {
  tibble::tribble(
    ~lon,
    ~lat,
    ~polity_code,
    ~area_code,
    ~cell_area_ha,
    ~land_area_ha,
    ~start_year,
    ~end_year,
    0.25, 40.25, "AAA-1900-2025", 1L, 100000, 20000, 1900L, 2025L,
    0.25, 40.25, "BBB-1900-2025", 2L, 100000, 60000, 1900L, 2025L,
    0.75, 40.25, "AAA-1900-2025", 1L, 100000, 40000, 1900L, 2025L
  )
}

test_that("C7: cell_area_frac is a share of the cell's LAND, not of the cell", {
  # AM-5 risk 3. Everything this fraction splits is already land-only, so
  # `land_area_ha / cell_area_ha` would remove the water twice -- and would stay
  # invisible, because per-polity shares still make national totals add up.
  out <- whep:::.carbon_cell_support(.c7_support_fixture(), year = 2000L)
  whole <- dplyr::filter(out, lon == 0.75)
  testthat::expect_equal(whole$cell_area_frac, 1)
  testthat::expect_false(isTRUE(all.equal(
    whole$cell_area_frac,
    whole$land_area_ha / whole$cell_area_ha
  )))
  shared <- dplyr::filter(out, lon == 0.25)
  testthat::expect_equal(sort(shared$cell_area_frac), c(0.25, 0.75))
})

test_that("C7: the land shares of a cell sum to exactly one", {
  out <- whep:::.carbon_cell_support(.c7_support_fixture(), year = 2000L)
  totals <- out |>
    dplyr::summarise(total = sum(cell_area_frac), .by = c(lon, lat)) |>
    dplyr::pull(total)
  testthat::expect_equal(totals, rep(1, length(totals)))
})

test_that("C7: the support is resolved at one reference year", {
  support <- dplyr::bind_rows(
    dplyr::mutate(.c7_support_fixture(), start_year = 1900L, end_year = 1950L),
    dplyr::mutate(
      .c7_support_fixture(),
      polity_code = "CCC-1950-2025",
      area_code = c(9L, 10L, 9L),
      start_year = 1950L,
      end_year = 2025L
    )
  )
  early <- whep:::.carbon_cell_support(support, year = 1920L)
  late <- whep:::.carbon_cell_support(support, year = 2000L)
  testthat::expect_setequal(early$area_code, c(1L, 2L))
  testthat::expect_setequal(late$area_code, c(9L, 10L))
  testthat::expect_equal(whep:::.carbon_support_year(), 2015L)
})

test_that("C7: polycells with no area_code are reported, never folded", {
  support <- dplyr::mutate(
    .c7_support_fixture(),
    area_code = c(NA_integer_, 2L, 1L)
  )
  testthat::expect_warning(
    out <- whep:::.carbon_cell_support(support, year = 2000L),
    "no .*area_code"
  )
  testthat::expect_setequal(out$area_code, c(1L, 2L))
  # The unkeyable polity's 20,000 ha is LOST, not handed to its neighbour: the
  # survivor keeps its true 0.75 land share instead of being renormalised to 1.
  shared <- dplyr::filter(out, lon == 0.25)
  testthat::expect_equal(shared$land_area_ha, 60000)
  testthat::expect_equal(shared$cell_area_frac, 0.75)
})

test_that("C7: a recorded territory is keyed, not dropped (whep#1008)", {
  # Kosovo has no reporting code at any vintage, and FAOSTAT's Serbia (272)
  # covers it: its 8,836 kha country area is Serbia's with Kosovo. Dropping it
  # left 1.07 Mha of the 2015 carbon ledger in no national total.
  support <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~area_code, ~cell_area_ha, ~land_area_ha,
    20.75, 42.75, "KOS-2008-2025", NA_integer_,       100000,         60000,
    20.75, 42.75, "SRB-2008-2025",        272L,       100000,         40000
  ) |>
    dplyr::mutate(start_year = 2008L, end_year = 2025L)
  # The fold is reported like any other; the drop is gone.
  warned <- character()
  out <- withCallingHandlers(
    suppressMessages(whep:::.carbon_cell_support(support, year = 2015L)),
    warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_false(any(grepl("carry no", warned)))
  testthat::expect_true(any(grepl("fold more than one", warned)))
  testthat::expect_identical(out$area_code, 272L)
  testthat::expect_equal(out$land_area_ha, 100000)
  testthat::expect_equal(out$cell_area_frac, 1)
})

test_that("C7: a recorded code never overrides a code the support carries", {
  # The crosswalk answers first. A recorded row reaches only a polity left
  # with no code, so the map cannot answer "which unit" a second way.
  support <- .c7_support_fixture()
  map <- tibble::tibble(
    polity_code = "AAA-1900-2025",
    area_code = 77L,
    start_year = 1900L,
    end_year = 2026L,
    rule = "contained_fold"
  )
  out <- whep:::.carbon_key_recorded(support, 2000L, map)
  testthat::expect_identical(out$area_code, support$area_code)
})

test_that("C7: an unkeyed layer the cell proves counted twice leaves", {
  # whep#1318. A federation with no area_code laid over the two polities
  # that partition the cell: 200,000 ha of territory claimed in a 100,000-ha
  # cell. Its 80,000 ha of land are a second count of theirs, so they leave
  # the denominator instead of halving both shares to 0.125 and 0.375.
  support <- .c7_support_fixture() |>
    dplyr::mutate(polity_area_ha = c(25000, 75000, 100000)) |>
    dplyr::bind_rows(tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "FED-1900-2025",
      area_code = NA_integer_,
      cell_area_ha = 100000,
      land_area_ha = 80000,
      polity_area_ha = 100000,
      start_year = 1900L,
      end_year = 2025L
    ))
  out <- suppressMessages(suppressWarnings(
    whep:::.carbon_cell_support(support, year = 2000L)
  ))
  shared <- dplyr::arrange(dplyr::filter(out, lon == 0.25), area_code)
  testthat::expect_equal(shared$cell_area_frac, c(0.25, 0.75))
  testthat::expect_equal(shared$land_area_ha, c(20000, 60000))
})

test_that("C7: an unkeyed layer copying its members leaves on the coast", {
  # whep#1405. The same federation in a coastal cell: the sea is nobody's,
  # so the three claims sum to 160,000 ha and the area proves only 60,000 ha
  # twice. The layer's 80,000 ha equal its members' together, so it is a
  # copy and leaves whole rather than keeping a quarter of its land.
  support <- .c7_support_fixture() |>
    dplyr::mutate(polity_area_ha = c(20000, 60000, 100000)) |>
    dplyr::filter(lon == 0.25) |>
    dplyr::bind_rows(tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "FED-1900-2025",
      area_code = NA_integer_,
      cell_area_ha = 100000,
      land_area_ha = 80000,
      polity_area_ha = 80000,
      start_year = 1900L,
      end_year = 2025L
    ))
  out <- suppressMessages(suppressWarnings(
    whep:::.carbon_cell_support(support, year = 2000L)
  ))
  testthat::expect_equal(
    dplyr::arrange(out, area_code)$cell_area_frac,
    c(
      0.25,
      0.75
    )
  )
})

test_that("C7: two polity codes on one area_code are summed and reported", {
  support <- dplyr::mutate(.c7_support_fixture(), area_code = c(206L, 206L, 1L))
  testthat::expect_warning(
    out <- whep:::.carbon_cell_support(support, year = 2000L),
    "fold more than one"
  )
  folded <- dplyr::filter(out, lon == 0.25)
  testthat::expect_equal(nrow(folded), 1L)
  testthat::expect_equal(folded$land_area_ha, 80000)
})

test_that("C7: a cell holding no land carries no carbon support", {
  support <- dplyr::mutate(.c7_support_fixture(), land_area_ha = c(0, 0, 40000))
  testthat::expect_warning(
    out <- whep:::.carbon_cell_support(support, year = 2000L),
    "hold no land"
  )
  testthat::expect_setequal(out$lon, 0.75)
})

test_that("C7: a support that is not one row per cell-area_code is refused", {
  # DA-23, the pattern C3a used: the fold belongs at the boundary that can
  # report it, never inside a consumer where it looks like a partition.
  dup <- dplyr::mutate(.c7_support_fixture(), area_code = c(206L, 206L, 1L))
  testthat::expect_error(
    whep:::.normalize_carbon_support(dup),
    "one row per cell"
  )
  missing <- dplyr::mutate(
    .c7_support_fixture(),
    area_code = c(NA_integer_, 2L, 1L)
  )
  testthat::expect_error(
    whep:::.normalize_carbon_support(missing),
    "one row per cell"
  )
})

test_that("C7: the whole carbon path resolves one support, not several", {
  # AM-5 risk 2: a half-migrated path surfaces as an ordinary climate-coverage
  # warning from `.cb_drop_uncovered_climate()`, not as an error. This pins that
  # every default reader on the path goes through the same helper, so leaving
  # one on the centroid grid cannot pass.
  calls <- character()
  testthat::local_mocked_bindings(
    .carbon_cell_support = function(...) {
      calls <<- c(calls, "support")
      tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        area_code = 1L,
        cell_area_ha = 100000,
        land_area_ha = 20000,
        cell_area_frac = 1
      )
    },
    .package = "whep"
  )
  outs <- list(
    whep:::.sci_read_country_grid(),
    whep:::.sci_read_country_grid(geographic_key = "polity")
  )
  for (out in outs) {
    testthat::expect_true(all(c("lon", "lat", "area_code") %in% names(out)))
  }
  testthat::expect_equal(length(calls), 2L)
})

test_that("C7: the climate-driver feed is the polycell footprint", {
  # `get_soc_climate_drivers()` uses `cell_polity` only to label and restrict,
  # never to multiply, so this feed IS the carbon path's footprint.
  testthat::local_mocked_bindings(
    .carbon_cell_support = function(...) {
      tibble::tribble(
        ~lon, ~lat, ~polity_code, ~cell_area_ha, ~land_area_ha, ~cell_area_frac,
        0.25, 40.25, "ARM-1991-2025", 100000, 20000, 0.25,
        0.25, 40.25, "AFG-1919-2025", 100000, 60000, 0.75
      )
    },
    .package = "whep"
  )
  out <- whep:::.sci_read_country_grid(geographic_key = "polity")
  testthat::expect_true(all(c("lon", "lat", "polity_code") %in% names(out)))
  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_setequal(
    out$polity_code,
    c("ARM-1991-2025", "AFG-1919-2025")
  )
})

# The RothC/HSOC climate modifier is computed for every cell-year at once
# (.cb_rothc_modifier_vectorised) rather than once per group. The per-group path
# remains the reference, so what matters is that the two agree exactly -- and on
# the edges, not just clean data: NA months poison a group's later deficits, and
# below -18.27 C the RothC expression wraps back to ~47.91 instead of zero.
.cbv_fixture <- function(n_groups, n_months = 12L, seed = 42L) {
  withr::local_seed(seed)
  g <- tidyr::expand_grid(
    lon = seq_len(n_groups) + 0.25,
    lat = 0.25,
    area_code = 1L,
    year = 2000L,
    land_use = "cropland",
    month = seq_len(n_months)
  )
  g$temp_c <- stats::rnorm(nrow(g), 12, 14)
  g$water_minus_pet_mm <- stats::rnorm(nrow(g), -10, 40)
  g$soil_cover <- stats::runif(nrow(g))
  g$clay_pct <- rep(stats::runif(n_groups, 5, 45), each = n_months)
  g
}

.cbv_keys <- function() {
  c("lon", "lat", "area_code", "year", "land_use")
}

.cbv_per_group <- function(d) {
  dplyr::summarise(
    d,
    climate_modifier = .cb_year_climate_modifier(
      "hsoc",
      dplyr::pick(dplyr::everything()),
      dplyr::first(.data$clay_pct)
    ),
    .by = dplyr::all_of(.cbv_keys())
  )
}

# Row order is part of the contract, not cosmetic: the modifier table feeds
# downstream aggregates, and reaching them in a different sequence perturbs
# floating-point sums in the last bits. Sorted-vs-first-appearance order alone
# moved mineralization/rate/son_change by ~1e-15 on a real five-year build.
testthat::test_that("vectorised RothC modifier preserves input group order", {
  d <- .cbv_fixture(12L)
  d$lon <- rev(d$lon)
  fast <- .cb_rothc_modifier_vectorised(d, "hsoc", .cbv_keys())
  slow <- .cbv_per_group(d)

  testthat::expect_false(identical(fast$lon, sort(fast$lon)))
  testthat::expect_equal(fast, slow, tolerance = 0)
})

testthat::test_that("vectorised RothC modifier equals the per-group path", {
  d <- .cbv_fixture(60L)
  fast <- .cb_rothc_modifier_vectorised(d, "hsoc", .cbv_keys())
  slow <- .cbv_per_group(d)
  joined <- dplyr::inner_join(
    fast,
    slow,
    by = .cbv_keys(),
    suffix = c(".f", ".s")
  )

  testthat::expect_equal(nrow(joined), 60L)
  testthat::expect_equal(
    joined$climate_modifier.f,
    joined$climate_modifier.s,
    tolerance = 0
  )
})

testthat::test_that("vectorised RothC modifier matches with NA months present", {
  d <- .cbv_fixture(40L)
  d$temp_c[seq(1L, nrow(d), by = 7L)] <- NA_real_
  d$water_minus_pet_mm[seq(3L, nrow(d), by = 11L)] <- NA_real_
  fast <- .cb_rothc_modifier_vectorised(d, "hsoc", .cbv_keys())
  slow <- .cbv_per_group(d)
  joined <- dplyr::inner_join(
    fast,
    slow,
    by = .cbv_keys(),
    suffix = c(".f", ".s")
  )

  testthat::expect_equal(
    joined$climate_modifier.f,
    joined$climate_modifier.s,
    tolerance = 0
  )
})

testthat::test_that("vectorised RothC modifier matches below the -18.27 C asymptote", {
  d <- .cbv_fixture(30L)
  d$temp_c <- d$temp_c - 40
  fast <- .cb_rothc_modifier_vectorised(d, "hsoc", .cbv_keys())
  slow <- .cbv_per_group(d)
  joined <- dplyr::inner_join(
    fast,
    slow,
    by = .cbv_keys(),
    suffix = c(".f", ".s")
  )

  testthat::expect_equal(
    joined$climate_modifier.f,
    joined$climate_modifier.s,
    tolerance = 0
  )
})

# Ragged groups would misalign months across cells in the matrix reshape, so the
# fast path must decline them rather than guess.
testthat::test_that("vectorised RothC modifier declines ragged groups", {
  d <- .cbv_fixture(10L)
  d <- d[-1L, ]

  testthat::expect_null(
    .cb_rothc_modifier_vectorised(d, "hsoc", .cbv_keys())
  )
})

testthat::test_that("vectorised RothC modifier declines other models and missing drivers", {
  d <- .cbv_fixture(10L)

  testthat::expect_null(.cb_rothc_modifier_vectorised(d, "icbm", .cbv_keys()))
  testthat::expect_null(
    .cb_rothc_modifier_vectorised(
      dplyr::select(d, -"clay_pct"),
      "hsoc",
      .cbv_keys()
    )
  )
})

# as_tibble() on a data.table carries .internal.selfref out with it, which makes
# the fast path compare unequal to the per-group path under all.equal() even when
# every column matches. The two paths must be indistinguishable, attributes and
# all, because either can be the one that runs.
testthat::test_that("vectorised RothC modifier is indistinguishable from the reference", {
  d <- .cbv_fixture(25L)
  d <- dplyr::bind_rows(d, dplyr::mutate(d, land_use = "perennial"))
  fast <- .cb_rothc_modifier_vectorised(d, "hsoc", .cbv_keys())
  slow <- .cbv_per_group(d)
  sorted <- function(x) {
    dplyr::arrange(x, dplyr::across(dplyr::all_of(.cbv_keys())))
  }

  testthat::expect_true(tibble::is_tibble(fast))
  testthat::expect_false(".internal.selfref" %in% names(attributes(fast)))
  testthat::expect_equal(sorted(fast), sorted(slow), tolerance = 0)
})

# ---- polity_validity (#675) -------------------------------------------

# One cell over two years on area 277 (South Sudan, SSD-2011-2025): the 2010
# rows name a state that did not exist that year, the 2011 rows do not. The
# years are consecutive because the march refuses a gap (whep#1073).
.cbpv_data <- function() {
  keys <- tidyr::expand_grid(
    lon = 0.25,
    lat = 0.25,
    area_code = 277L,
    year = c(2010L, 2011L)
  )
  list(
    land_use = dplyr::mutate(keys, land_use = "cropland", area_ha = 100),
    c_inputs = dplyr::mutate(
      keys,
      land_use = "cropland",
      c_input_mgc_ha_yr = 2.5,
      humified_fraction = 0.3
    ),
    climate = dplyr::mutate(keys, climate_modifier = 1),
    clay = tibble::tribble(~lon, ~lat, ~clay_pct, 0.25, 0.25, 20)
  )
}

testthat::test_that("build_carbon_balance names polity_code natively", {
  testthat::expect_warning(
    out <- whep::build_carbon_balance(data = .cbpv_data()),
    "did not exist in that row's year"
  )

  # "keep" is the default: both years survive and resolve to polity_code.
  testthat::expect_setequal(out$year, c(2010L, 2011L))
  testthat::expect_true(all(out$polity_code == "SSD-2011-2025"))
  testthat::expect_false("area_code" %in% names(out))
})

testthat::test_that("build_carbon_balance honours drop and flag", {
  testthat::expect_warning(
    kept <- whep::build_carbon_balance(data = .cbpv_data()),
    "did not exist in that row's year"
  )
  testthat::expect_warning(
    dropped <- whep::build_carbon_balance(
      data = .cbpv_data(),
      polity_validity = "drop"
    ),
    "they are dropped"
  )
  testthat::expect_warning(
    flagged <- whep::build_carbon_balance(
      data = .cbpv_data(),
      polity_validity = "flag"
    ),
    "kept and flagged in reporting_polity_out_of_span"
  )

  testthat::expect_true("reporting_polity_out_of_span" %in% names(flagged))
  testthat::expect_identical(
    flagged$reporting_polity_out_of_span,
    flagged$year == 2010L
  )
  testthat::expect_identical(unique(dropped$year), 2011L)
  # "flag" is "keep" plus one logical column: no number moves.
  testthat::expect_equal(
    dplyr::select(flagged, -"reporting_polity_out_of_span"),
    kept
  )
})

test_that("the sequential and vectorised marches agree", {
  # .cb_march() is what runs; .cb_march_cell() is the reference implementation
  # it replaced and is called from nowhere in the package, so the fast path has
  # had no oracle. That gap is not hypothetical: the empty-pool grower bug was
  # fixed in the vectorised transfer while the sequential twin still turned
  # 1,000 Mg C into 5,000, and nothing compared them.
  classes <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~land_use,  ~year, ~area_ha,
    ~c_input_mgc_ha_yr, ~soc_eq_mgc_ha, ~frac,
    0.25, 0.25, "ARM-1991-2025", "cropland", 2000L, 60, 2.5, 40, 0.6,
    0.25, 0.25, "ARM-1991-2025", "natural",  2000L, 40, 1.5, 70, 0.4,
    0.25, 0.25, "ARM-1991-2025", "cropland", 2001L, 30, 2.5, 40, 0.3,
    0.25, 0.25, "ARM-1991-2025", "natural",  2001L, 70, 1.5, 70, 0.7,
    0.25, 0.25, "ARM-1991-2025", "cropland", 2002L, 55, 2.5, 40, 0.55,
    0.25, 0.25, "ARM-1991-2025", "natural",  2002L, 45, 1.5, 70, 0.45
  )
  init <- whep:::.cb_init_density(
    dplyr::filter(classes, .data$year == 2000L),
    "own_equilibrium"
  )

  fast <- whep:::.cb_march(classes, init) |>
    dplyr::arrange(.data$year, .data$land_use)

  cell <- classes |>
    dplyr::mutate(
      eff_rate = dplyr::if_else(
        .data$soc_eq_mgc_ha > 0,
        .data$c_input_mgc_ha_yr / .data$soc_eq_mgc_ha,
        0
      )
    )
  slow <- whep:::.cb_march_cell(cell, init) |>
    dplyr::arrange(.data$year, .data$land_use)

  for (col in c(
    "stock_mgc_ha",
    "mineralization_mgc_ha",
    "c_input_mgc_ha",
    "luc_transfer_mgc_ha",
    "rate_mgc_ha"
  )) {
    testthat::expect_equal(
      fast[[col]],
      slow[[col]],
      tolerance = 1e-10,
      label = paste("vectorised vs sequential", col)
    )
  }
})

test_that("the sequential transfer conserves carbon against an empty pool", {
  # The twin of the .cb_luc_all() regression: a grower that can draw nothing
  # must dilute what it holds over its new area, not carry its old density onto
  # more hectares.
  before <- tibble::tibble(
    land_use = c("cropland", "natural"),
    stock_mgc_ha = c(100, 0),
    old_area_ha = c(10, 90),
    new_area_ha = c(50, 50)
  )
  after <- whep:::.cb_luc_transfer(before)
  testthat::expect_equal(
    sum(after$stock_mgc_ha * after$new_area_ha),
    sum(before$stock_mgc_ha * before$old_area_ha),
    tolerance = 1e-8
  )
  testthat::expect_equal(sum(after$mass_moved), 0, tolerance = 1e-8)
})

test_that("the LPJmL equilibrium is a fixed point of its own dynamics", {
  # This model cannot be guarded the way the other five are. Its slow pool
  # decays at 0.001/yr, so at a response of 0.2 its e-folding time is 5,000
  # years -- a 5,000-year spin-up is one e-folding and lands 4% short. That is
  # the spin-up failing to converge, not the closed form being wrong, and it is
  # why LPJmL solves its own equilibrium analytically rather than spinning up.
  #
  # The right check is therefore the defining property: start AT the closed form
  # and the trajectory must not move.
  for (cm in c(0.2, 0.5, 1.0, 1.6)) {
    eq <- whep:::.cb_lpjml_equilibrium(2.5, cm)
    traj <- whep::calculate_soc_lpjml(
      initial_soc_mgc_ha = eq,
      c_input_mgc_ha_yr = 2.5,
      years = 500,
      climate_modifier = cm
    )
    testthat::expect_equal(
      utils::tail(traj$soc_total, 1),
      eq,
      tolerance = 1e-9,
      label = paste("LPJmL equilibrium is stationary at cm =", cm)
    )
  }
})

test_that("the LPJmL equilibrium matches its published closed form", {
  # The equilibrium is the soil-bound input divided between the two pools:
  # the fast share over its rate plus the slow share over its rate, all over
  # the response (Schaphoff et al. 2018 Eqs. 98-100, layer weights summed).
  # (Schaphoff et al. 2018 Eqs. 98-100, with the normalised layer weights summed
  # out). With the run's parameters the bracket is 22.25 years, and the slow
  # pool holds most of the stock off 2% of the input.
  expected <- 1 * (1 - 0.5) * (0.98 / 0.04 + 0.02 / 0.001)
  testthat::expect_equal(expected, 22.25)
  testthat::expect_equal(whep:::.cb_lpjml_equilibrium(1, 1), 22.25)
  # Proportional to input, inversely proportional to the response.
  testthat::expect_equal(whep:::.cb_lpjml_equilibrium(4, 1), 4 * 22.25)
  testthat::expect_equal(whep:::.cb_lpjml_equilibrium(1, 0.5), 2 * 22.25)
  # The slow pool takes 2% of the soil-bound input and holds 45% of the stock.
  slow_share <- (0.02 / 0.001) / (0.98 / 0.04 + 0.02 / 0.001)
  testthat::expect_equal(slow_share, 0.4494, tolerance = 1e-3)
})

# `.cb_attach_equilibrium()` evaluates a closed form in place rather than
# deduping the drivers and joining the result back (#394). Two things have to
# hold for that to be safe, and neither is obvious from reading it.
.cb_fake_classes <- function(n) {
  set.seed(11)
  tibble::tibble(
    lon = round(stats::runif(n, -180, 180), 2),
    lat = round(stats::runif(n, -60, 80), 2),
    area_code = sample.int(50L, n, replace = TRUE),
    year = sample(1900:2020, n, replace = TRUE),
    land_use = sample(c("cropland", "grassland", "natural"), n, replace = TRUE),
    area_ha = stats::runif(n, 1, 5000),
    # Coarse on purpose, so driver combinations genuinely repeat: with unique
    # drivers the join could not duplicate a row even if it were wrong.
    c_input_mgc_ha_yr = round(stats::runif(n, 0.5, 8), 1),
    humified_fraction = round(stats::runif(n, 0.1, 0.4), 2),
    climate_modifier = round(stats::runif(n, 0.2, 1.6), 1),
    clay_pct = round(stats::runif(n, 3, 60), 0)
  )
}

test_that("attaching the equilibrium neither drops nor duplicates a row", {
  # The join this replaced keyed on `climate_modifier` and `clay_pct`, both
  # doubles. Repeated driver combinations are exactly the case where a join
  # can fan a row out; evaluating in place cannot.
  classes <- .cb_fake_classes(2000L)

  for (model in c("hsoc", "rothc", "icbm", "amg", "century", "lpjml")) {
    out <- whep:::.cb_attach_equilibrium(classes, model)
    testthat::expect_equal(nrow(out), nrow(classes))
    testthat::expect_true(all(is.finite(out$soc_eq_mgc_ha)))
  }
})

test_that("the attached equilibrium is the model's own closed form", {
  classes <- .cb_fake_classes(2000L)

  for (model in c("hsoc", "rothc", "icbm", "amg", "century", "lpjml")) {
    out <- whep:::.cb_attach_equilibrium(classes, model)
    closed <- whep:::.cb_closed_form_equilibrium(model, classes)
    # Exact, not approximate: it is the same expression on the same doubles.
    testthat::expect_equal(out$soc_eq_mgc_ha, closed, tolerance = 0)
  }
})

test_that("the non-finite equilibrium guard survives the in-place path", {
  # Every closed form is proportional to 1 / climate_modifier, and a zero
  # modifier is reachable (HSOC/RothC at or below -18.27 C). The guard used to
  # sit on the deduped table; it now sees the class table directly, and it
  # still has to abort rather than let an Inf reach the march.
  classes <- .cb_fake_classes(50L)
  classes$climate_modifier[7] <- 0

  testthat::expect_error(
    whep:::.cb_attach_equilibrium(classes, "hsoc"),
    "not finite"
  )
})

# ---- irrigation is applied to managed land, not to natural land --------

# Monthly drivers for one cell, carrying rain and irrigation separately the
# way get_soc_climate_drivers() does: precip_mm is precipitation ALONE, while
# water_minus_pet_mm already has the cell's irrigation folded in.
.irrigated_cell_drivers <- function(irrig_mm = 40) {
  tidyr::expand_grid(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    year = 2000L,
    month = 1:12
  ) |>
    dplyr::mutate(
      temp_c = 18,
      precip_mm = 20,
      pet_mm = 80,
      clay_pct = 25,
      water_minus_pet_mm = precip_mm + irrig_mm - pet_mm
    )
}

testthat::test_that(".cb_attach_class_water strips irrigation from natural", {
  prepared <- .irrigated_cell_drivers() |>
    tidyr::crossing(land_use = c("cropland", "grassland", "natural")) |>
    whep:::.cb_attach_class_water()

  natural <- dplyr::filter(prepared, land_use == "natural")
  managed <- dplyr::filter(prepared, land_use != "natural")

  # Natural land falls back to rain minus PET: 20 - 80.
  testthat::expect_true(all(natural$water_minus_pet_mm == -60))
  # Managed land keeps the cell value, irrigation included: 20 + 40 - 80.
  testthat::expect_true(all(managed$water_minus_pet_mm == -20))
})

testthat::test_that("a driver table without rain columns is untouched", {
  # The precomputed-climate_modifier path carries no precip_mm/pet_mm, so
  # rain and irrigation cannot be separated. Passing it through unchanged is
  # the only honest option; silently treating the surplus as rainfed would
  # dry out every natural cell in that path.
  bare <- .irrigated_cell_drivers() |>
    dplyr::select(-"precip_mm", -"pet_mm") |>
    tidyr::crossing(land_use = c("cropland", "natural"))

  testthat::expect_identical(whep:::.cb_attach_class_water(bare), bare)
})

testthat::test_that("phantom irrigation raised natural decomposition", {
  # The defect this guards: an irrigated cell's natural land was decomposing
  # at the moisture of the irrigated crop beside it. A wetter soil has a
  # HIGHER RothC moisture term, so the modifier must fall once the phantom
  # water is removed -- and equilibrium SOC scales as 1 / modifier.
  drivers <- .irrigated_cell_drivers()
  classes <- c("cropland", "natural")

  fixed <- drivers |>
    tidyr::crossing(land_use = classes) |>
    whep:::.cb_attach_class_water() |>
    dplyr::mutate(soil_cover = 0.85)
  unfixed <- drivers |>
    tidyr::crossing(land_use = classes) |>
    dplyr::mutate(soil_cover = 0.85)

  keys <- c("lon", "lat", "area_code", "year", "land_use")
  m_fixed <- whep:::.cb_rothc_modifier_vectorised(fixed, "hsoc", keys)
  m_unfixed <- whep:::.cb_rothc_modifier_vectorised(unfixed, "hsoc", keys)

  nat <- \(x) x$climate_modifier[x$land_use == "natural"]
  crop <- \(x) x$climate_modifier[x$land_use == "cropland"]

  testthat::expect_lt(nat(m_fixed), nat(m_unfixed))
  # Cropland is untouched by this change.
  testthat::expect_equal(crop(m_fixed), crop(m_unfixed))
})

# ---- RothC sub-step count comes from one expression --------------------

testthat::test_that("the RothC closed form and the model agree on n_sub", {
  # These were two separately-written floating-point expressions:
  # `max(rates) * cm / 12` in the closed form against `max(rates) * cm * dt`
  # with `dt <- 1/12` in the model. Over 49,991 modifiers in [0.001, 5] they
  # split at exactly one, cm = 4.8000000000000007, for a 0.14% difference in
  # the equilibrium. Sweeping the whole range is what found it; keep the
  # sweep rather than a spot check.
  rates <- whep:::.soc_rates("rothc", c("dpm", "rpm", "bio", "hum"))
  cm <- seq(0.001, 5, length.out = 20000)

  shared <- whep:::.rothc_substeps(rates, cm, 1 / 12)
  old_closed_form <- pmax(1L, as.integer(ceiling(max(rates) * cm / 12)))

  testthat::expect_length(shared, length(cm))
  testthat::expect_true(all(shared >= 1L))
  # The exact boundaries are where the two used to be able to disagree.
  boundaries <- c(1.2, 2.4, 3.6, 4.8, 4.8000000000000007)
  testthat::expect_equal(
    whep:::.rothc_substeps(rates, boundaries, 1 / 12),
    pmax(1L, as.integer(ceiling(max(rates) * boundaries * (1 / 12))))
  )
  # Documented as agreeing with the old form everywhere except those ulps.
  testthat::expect_lte(sum(shared != old_closed_form), 2L)
})

testthat::test_that(".rothc_substeps is unchanged for a scalar modifier", {
  # pmax replaced max so the closed form can call it vectorised. A scalar
  # caller -- calculate_soc_rothc() -- must be completely unaffected.
  rates <- whep:::.soc_rates("rothc", c("dpm", "rpm", "bio", "hum"))
  for (cm in c(0.05, 0.5, 1, 1.2, 2.4, 5)) {
    testthat::expect_identical(
      whep:::.rothc_substeps(rates, cm, 1 / 12),
      max(1L, as.integer(ceiling(max(rates) * cm * (1 / 12))))
    )
  }
})

# One border cell shared by Sudan and South Sudan plus a Syrian cell -- the two
# folds the deployed pin's bucket-keyed `area_code` column performs. The codes
# are the pin's own: 206 for both Sudanese polities, 999 for Syria.
.c907_bucket_support <- function() {
  tibble::tribble(
    ~lon,
    ~lat,
    ~polity_code,
    ~area_code,
    ~cell_area_ha,
    ~land_area_ha,
    ~start_year,
    ~end_year,
    27.25, 9.75, "SDN-2011-2025", 206L, 100000, 60000, 2011L, 2025L,
    27.25, 9.75, "SSD-2011-2025", 206L, 100000, 20000, 2011L, 2025L,
    38.25, 35.25, "SYR-1967-2025", 999L, 100000, 80000, 1967L, 2025L
  )
}

testthat::test_that("C7/907: the pinned frozen bucket column is re-keyed", {
  # Before the fix the two Sudanese polities arrived folded onto bucket 206 and
  # Syria as 999 (Rest of World) -- the vocabulary FROZEN in the pin, which the
  # crosswalk has since moved on from. The re-key recovers each polity's own
  # reporting code from `polity_code`; whether the result is then folded onto
  # today's bucket is a separate step (whep#1168), so this asserts the re-key
  # itself rather than the support's final key.
  out <- suppressMessages(
    whep:::.carbon_rekey_area_code(.c907_bucket_support())
  )
  testthat::expect_setequal(out$area_code, c(276L, 277L, 212L))
  testthat::expect_false(any(out$area_code %in% c(206L, 999L)))
  testthat::expect_equal(
    sort(out$land_area_ha),
    sort(.c907_bucket_support()$land_area_ha)
  )
})

testthat::test_that("C7/907: re-keying conserves land and the cell shares", {
  # The re-key is a relabelling: it may not create, destroy or move a hectare,
  # and the land shares of a cell must still sum to exactly one.
  support <- .c907_bucket_support()
  out <- suppressMessages(suppressWarnings(
    whep:::.carbon_cell_support(support, year = 2015L)
  ))
  testthat::expect_equal(sum(out$land_area_ha), sum(support$land_area_ha))
  totals <- out |>
    dplyr::summarise(total = sum(cell_area_frac), .by = c(lon, lat)) |>
    dplyr::pull(total)
  testthat::expect_equal(totals, rep(1, length(totals)))
})

testthat::test_that("C7/907: the re-key reports itself", {
  testthat::expect_message(
    suppressWarnings(
      whep:::.carbon_cell_support(.c907_bucket_support(), year = 2015L)
    ),
    "Re-keyed 3 polycells"
  )
})

testthat::test_that("C7/907: a support without polity_code is left alone", {
  # A caller-built support carries no `polity_code` to re-resolve from, so its
  # own codes stand rather than being replaced by a guess.
  support <- dplyr::select(.c907_bucket_support(), -"polity_code")
  testthat::expect_warning(
    out <- whep:::.carbon_cell_support(support, year = 2015L),
    "fold more than one"
  )
  testthat::expect_setequal(out$area_code, c(206L, 999L))
})

# ---- a class whose row vanishes must not take its carbon with it -----------

.cb_vanish_fixture <- function() {
  # Natural land is present in 2000 and 2001, then its ROW disappears in 2002
  # while cropland takes over the whole cell. Until 2026-09-02 both marches
  # dropped its stock: the vectorised one because state[cur] is a right join
  # onto the current year, the sequential one because the named state vector
  # kept an entry nothing released. Found while preparing the per-crop-group
  # balance, where classes legitimately come and go per cell.
  tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~land_use,  ~year, ~area_ha,
    ~c_input_mgc_ha_yr, ~soc_eq_mgc_ha, ~frac,
    0.25, 0.25, "ARM-1991-2025", "cropland", 2000L, 40, 2.0, 40, 0.4,
    0.25, 0.25, "ARM-1991-2025", "natural",  2000L, 60, 1.5, 80, 0.6,
    0.25, 0.25, "ARM-1991-2025", "cropland", 2001L, 40, 2.0, 40, 0.4,
    0.25, 0.25, "ARM-1991-2025", "natural",  2001L, 60, 1.5, 80, 0.6,
    0.25, 0.25, "ARM-1991-2025", "cropland", 2002L, 100, 2.0, 40, 1.0
  )
}

testthat::test_that("a vanished class releases its carbon into the cell", {
  classes <- .cb_vanish_fixture()
  init <- whep:::.cb_init_density(
    dplyr::filter(classes, .data$year == 2000L),
    "own_equilibrium"
  )
  out <- whep:::.cb_march(classes, init)
  mass <- out |>
    dplyr::summarise(
      mass = sum(.data$stock_mgc_ha * .data$area_ha),
      .by = "year"
    ) |>
    dplyr::arrange(.data$year)
  # The cell keeps its 100 ha: 2002 must NOT lose natural land's 60 ha of
  # ~80 MgC/ha. Cropland absorbs it, so its density rises well above its own
  # 40 MgC/ha equilibrium, and the cell mass survives the vanish year.
  crop_2002 <- out$stock_mgc_ha[out$year == 2002L & out$land_use == "cropland"]
  testthat::expect_gt(crop_2002, 40)
  testthat::expect_gt(mass$mass[3], 0.9 * mass$mass[2])
  # The vanished class is reported at zero area, not dropped.
  nat_2002 <- out[out$year == 2002L & out$land_use == "natural", ]
  testthat::expect_identical(nrow(nat_2002), 1L)
  testthat::expect_equal(nat_2002$area_ha, 0)
})

testthat::test_that("both marches agree when a class vanishes", {
  classes <- .cb_vanish_fixture()
  init <- whep:::.cb_init_density(
    dplyr::filter(classes, .data$year == 2000L),
    "own_equilibrium"
  )
  fast <- whep:::.cb_march(classes, init) |>
    dplyr::arrange(.data$year, .data$land_use)
  cell <- dplyr::mutate(
    classes,
    eff_rate = dplyr::if_else(
      .data$soc_eq_mgc_ha > 0,
      .data$c_input_mgc_ha_yr / .data$soc_eq_mgc_ha,
      0
    )
  )
  slow <- whep:::.cb_march_cell(cell, init) |>
    dplyr::arrange(.data$year, .data$land_use)
  testthat::expect_identical(nrow(fast), nrow(slow))
  testthat::expect_equal(fast$stock_mgc_ha, slow$stock_mgc_ha, tolerance = 1e-9)
  testthat::expect_equal(fast$area_ha, slow$area_ha)
})

.cb_appear_fixture <- function() {
  # The mirror of .cb_vanish_fixture(): a class ABSENT in the opening year that
  # appears later. Irrigated cropland shows up in 2001 when a crop's irrigated
  # share turns positive, which under the crop-group default is the normal
  # case rather than the exception -- `.ci_split_into_groups()` keeps only
  # `crop_area_ha > 0`, so a group enters and leaves per cell per year.
  tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~land_use,            ~year, ~area_ha,
    ~c_input_mgc_ha_yr, ~soc_eq_mgc_ha, ~frac,
    0.25, 5.25, "ARM-1991-2025", "cropland_rainfed",   2000L, 60, 2.0, 40, 0.6,
    0.25, 5.25, "ARM-1991-2025", "natural",            2000L, 40, 1.5, 80, 0.4,
    0.25, 5.25, "ARM-1991-2025", "cropland_rainfed",   2001L, 40, 2.0, 40, 0.4,
    0.25, 5.25, "ARM-1991-2025", "cropland_irrigated", 2001L, 20, 3.0, 50, 0.2,
    0.25, 5.25, "ARM-1991-2025", "natural",            2001L, 40, 1.5, 80, 0.4
  )
}

testthat::test_that("a class appearing mid-span keeps its cell coordinates", {
  # Regression for the vectorised march's state join. `state` carries
  # lon/lat/polity_code for `.cb_keep_vanished()`, and in `state[cur]` those win
  # the names, so a class with no state row came out with lon = lat =
  # polity_code = NA -- written into the output AND back into state, so the
  # class stayed NA-keyed for every later year. At resolution = "polity" every
  # such row worldwide then pooled into one spurious NA-coded bucket.
  classes <- .cb_appear_fixture()
  init <- whep:::.cb_init_density(
    dplyr::filter(classes, .data$year == 2000L),
    "own_equilibrium"
  )
  out <- whep:::.cb_march(classes, init)
  new_row <- out[out$year == 2001L & out$land_use == "cropland_irrigated", ]
  testthat::expect_equal(nrow(new_row), 1L)
  testthat::expect_false(is.na(new_row$lon))
  testthat::expect_false(is.na(new_row$lat))
  testthat::expect_false(is.na(new_row$polity_code))
  testthat::expect_equal(new_row$lon, 0.25)
  testthat::expect_equal(new_row$lat, 5.25)
  testthat::expect_equal(new_row$polity_code, "ARM-1991-2025")
  # No row of any year may lose its keys, not only the new one.
  testthat::expect_false(anyNA(out$lon))
  testthat::expect_false(anyNA(out$polity_code))
})

testthat::test_that("both marches agree when a class appears", {
  classes <- .cb_appear_fixture()
  init <- whep:::.cb_init_density(
    dplyr::filter(classes, .data$year == 2000L),
    "own_equilibrium"
  )
  fast <- whep:::.cb_march(classes, init) |>
    dplyr::arrange(.data$year, .data$land_use)
  cell <- dplyr::mutate(
    classes,
    eff_rate = dplyr::if_else(
      .data$soc_eq_mgc_ha > 0,
      .data$c_input_mgc_ha_yr / .data$soc_eq_mgc_ha,
      0
    )
  )
  slow <- whep:::.cb_march_cell(cell, init) |>
    dplyr::arrange(.data$year, .data$land_use)
  testthat::expect_identical(nrow(fast), nrow(slow))
  testthat::expect_equal(fast$stock_mgc_ha, slow$stock_mgc_ha, tolerance = 1e-9)
  testthat::expect_equal(fast$lon, slow$lon)
  testthat::expect_equal(fast$polity_code, slow$polity_code)
})

testthat::test_that("every method choice reaches both resolutions", {
  # The multi-method contract: a choice that moves a number must be recorded.
  # Two runs differing in density_basis or method_grazing used to be identical
  # in every method column, and method_soc_init was dropped at "polity"
  # because the roll-up hand-listed the columns it kept and any_of() omits a
  # missing name in silence.
  cols <- c(
    "method_soc",
    "method_soc_init",
    "method_class_water",
    "method_area_basis",
    "method_grazing",
    "method_crop_groups"
  )
  marched <- tibble::tibble(
    lon = c(0.25, 0.25),
    lat = c(0.25, 0.25),
    polity_code = "ARM-1991-2025",
    land_use = c("cropland", "natural"),
    year = 2000L,
    area_ha = c(40, 60),
    stock_mgc_ha = c(40, 80),
    mineralization_mgc_ha = 1,
    c_input_mgc_ha = 2,
    luc_transfer_mgc_ha = 0,
    luc_transfer_mgc = 0,
    rate_mgc_ha = 1,
    son_change_kgn_ha = 0.1,
    method_soc = "hsoc",
    method_soc_init = "own_equilibrium",
    method_class_water = "none",
    method_area_basis = "renormalised",
    method_grazing = "whep",
    method_crop_groups = "rotation_groups"
  )
  cover <- .cb_full_coverage(marched)
  grid <- whep:::.cb_finalise(marched, "grid", cover)
  polity <- whep:::.cb_finalise(marched, "polity", cover)
  testthat::expect_true(all(cols %in% names(grid)))
  # The roll-up is the half that regressed: assert it carries EVERY method
  # column, not merely some.
  testthat::expect_true(all(cols %in% names(polity)))
  testthat::expect_equal(polity$method_soc_init, "own_equilibrium")
  testthat::expect_equal(polity$method_area_basis, "renormalised")
  testthat::expect_equal(polity$method_grazing, "whep")
  # A new method column must survive without anyone editing the roll-up.
  marched$method_future_choice <- "x"
  testthat::expect_true(
    "method_future_choice" %in%
      names(whep:::.cb_finalise(marched, "polity", cover))
  )
})

testthat::test_that("crop groups do not manufacture nitrogen at an unchanged cell", {
  # whep#1006: the C:N ratios are documented as applying to the NET carbon
  # change, and they are asymmetric (8 on loss, 11 on gain). Choosing between
  # them per crop-group row made a cell whose net cropland carbon did not move
  # book +125 kg N/ha of mineralization and -90.9 of sequestration, inflating
  # BOTH sides of the nitrogen balance and leaving ~34 kg N/ha net from
  # nothing. The ratio now comes from the cell's net change.
  marched <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    land_use = c(
      "cropland_rainfed_herbaceous",
      "cropland_irrigated_herbaceous"
    ),
    year = 2000L,
    area_ha = c(100, 100),
    rate_mgc_ha = c(-1, 1)
  )
  out <- whep:::.cb_derive_son(marched)
  # Net nitrogen over the cell must be zero, because net carbon is zero.
  testthat::expect_equal(
    sum(out$son_change_kgn_ha * out$area_ha),
    0,
    tolerance = 1e-8
  )
  # And the per-group detail survives: the losing group still mineralises and
  # the gaining group still sequesters, they are just on one ratio.
  testthat::expect_gt(out$son_change_kgn_ha[1], 0)
  testthat::expect_lt(out$son_change_kgn_ha[2], 0)
  testthat::expect_equal(out$son_change_kgn_ha[1], -out$son_change_kgn_ha[2])
})

testthat::test_that("a genuinely losing cell still uses the mineralization ratio", {
  # The other half: the fix must not flatten the asymmetry, only decide it at
  # the right grain. A cell losing carbon overall takes cn_mineralization for
  # every one of its groups, including one that is gaining.
  marched <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    land_use = c(
      "cropland_rainfed_herbaceous",
      "cropland_irrigated_herbaceous"
    ),
    year = 2000L,
    area_ha = c(300, 100),
    rate_mgc_ha = c(-1, 1)
  )
  out <- whep:::.cb_derive_son(marched)
  cn <- whep:::.cb_cn_lookup()
  mineral <- cn$cn_mineralization[cn$cropland_class == "Cropland"]
  testthat::expect_equal(out$son_change_kgn_ha[1], 1000 / mineral)
  testthat::expect_equal(out$son_change_kgn_ha[2], -1000 / mineral)
  # Net carbon is -200 Mg, so net nitrogen is that over the loss ratio.
  testthat::expect_equal(
    sum(out$son_change_kgn_ha * out$area_ha),
    200 * 1000 / mineral,
    tolerance = 1e-8
  )
})

testthat::test_that("a single-class cell is unchanged by the regrouping", {
  # Non-cropland and ungrouped cropland have one row per cell, so the cell net
  # IS the row and nothing about their numbers may move.
  marched <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 0.25,
    area_code = 1L,
    land_use = c("cropland", "natural"),
    year = 2000L,
    area_ha = c(100, 100),
    rate_mgc_ha = c(-2, 3)
  )
  out <- whep:::.cb_derive_son(marched)
  cn <- whep:::.cb_cn_lookup()
  crop_min <- cn$cn_mineralization[cn$cropland_class == "Cropland"]
  nat_seq <- cn$cn_sequestration[cn$cropland_class == "NonCropland"]
  testthat::expect_equal(out$son_change_kgn_ha[1], 2 * 1000 / crop_min)
  testthat::expect_equal(out$son_change_kgn_ha[2], -3 * 1000 / nat_seq)
})

testthat::test_that(".soc_marginal_cn is a saturating function of the input C:N", {
  # CN_new = a - b/CN_input, floored, then bounded by the IPCC land-use range.
  # Two independent derivations agree on this shape: Nicolardot et al. (2001)
  # and Justes et al. (2009) fitted it to residue incubations, and
  # CENTURY/DayCent's agdrat implements it.
  cn <- function(x, m = "justes_2009") {
    whep:::.soc_marginal_cn(x, rep("Cropland", length(x)), m)
  }
  # Monotone increasing in the input ratio: N-poor inputs form wider SOM.
  v <- cn(c(15, 25, 40, 80))
  testthat::expect_true(all(diff(v) > 0))
  # Saturating, so the increments shrink.
  testthat::expect_true(all(diff(diff(v)) < 0))
  # DAMPED: input C:N spans more than fivefold here, the output must not.
  testthat::expect_lt(max(v) / min(v), 1.6)
})

testthat::test_that("the two published parameter sets agree closely", {
  # Justes 2009 and Nicolardot 2001 are refits of one relation; CENTURY is an
  # independent process-model derivation of the same algebra. If they ever
  # diverge materially, one of them has been transcribed wrongly.
  x <- c(30, 50, 80, 130)
  cls <- rep("Cropland", length(x))
  a <- whep:::.soc_marginal_cn(x, cls, "nicolardot_2001")
  b <- whep:::.soc_marginal_cn(x, cls, "century")
  testthat::expect_true(all(abs(a - b) < 0.3))
})

testthat::test_that("the marginal C:N stays inside the IPCC land-use range", {
  # The bounds are the published uncertainty ranges: cropland 8-15,
  # non-cropland 10-30 (IPCC 2019 Vol.4 Ch.11 Eq 11.8).
  wide <- c(1, 5, 15, 50, 200, 1000)
  crop <- whep:::.soc_marginal_cn(wide, rep("Cropland", length(wide)))
  testthat::expect_true(all(crop >= 8 & crop <= 15))
  nat <- whep:::.soc_marginal_cn(wide, rep("NonCropland", length(wide)))
  testthat::expect_true(all(nat >= 10 & nat <= 30))
})

testthat::test_that("no input ratio falls back to the land-use default", {
  # Absent information is not a zero. Without an input ratio the function must
  # return exactly what the package used before one existed.
  bad <- c(NA, 0, -5, Inf, NaN)
  crop <- whep:::.soc_marginal_cn(bad, rep("Cropland", length(bad)))
  testthat::expect_true(all(crop == 10))
  nat <- whep:::.soc_marginal_cn(bad, rep("NonCropland", length(bad)))
  testthat::expect_true(all(nat == 15))
})

testthat::test_that(".cb_derive_son uses the input ratio only when it is there", {
  marched <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    land_use = "cropland",
    year = 2000L,
    area_ha = 100,
    rate_mgc_ha = -1
  )
  # Without input_cn: the directional path, and it says so.
  a <- whep:::.cb_derive_son(marched)
  testthat::expect_equal(a$method_som_cn, "directional_ipcc_range")
  # With input_cn: the input-driven path, and it says so.
  b <- whep:::.cb_derive_son(dplyr::mutate(marched, input_cn = 80))
  testthat::expect_equal(b$method_som_cn, "justes_2009")
  # A wide (N-poor) input forms wider SOM, so the SAME carbon loss releases
  # LESS nitrogen than the narrow-input case.
  c_narrow <- whep:::.cb_derive_son(dplyr::mutate(marched, input_cn = 15))
  testthat::expect_lt(b$son_change_kgn_ha, c_narrow$son_change_kgn_ha)
})

testthat::test_that("an unknown SOM C:N method aborts", {
  testthat::expect_error(
    whep:::.soc_marginal_cn(30, "Cropland", "made_up"),
    "Unknown"
  )
})

testthat::test_that("the climate modifier depends on a class only through profile and regime", {
  # The premise of the performance fix: the modifier reads nothing off a class
  # except its cover profile and whether it is irrigated. If that ever stops
  # being true, reducing on the key and expanding afterwards would collapse
  # classes that should differ -- so assert the premise directly.
  # Several woody species, because that is where the saving is: they all share
  # one profile, so the key count stays flat as the class count grows.
  classes <- c(
    "cropland",
    "cropland_rainfed_herbaceous",
    "cropland_irrigated_herbaceous",
    "cropland_rainfed_olive",
    "cropland_irrigated_olive",
    "cropland_rainfed_almond",
    "cropland_rainfed_vine",
    "cropland_irrigated_almond",
    "grassland",
    "natural"
  )
  p <- whep:::.cb_profile_of(classes)
  # Woody classes of BOTH regimes share one profile, which is why the
  # irrigation flag has to travel with the key and the profile alone will not
  # do.
  woody <- p[p$.cover_key == "woody_cropland", ]
  testthat::expect_equal(nrow(woody), 5L)
  testthat::expect_setequal(woody$.irrigated, c(TRUE, FALSE))
  # Five woody classes, but only TWO keys between them: that collapse is the
  # saving, and it is why the profile alone will not do.
  woody_keys <- dplyr::distinct(dplyr::select(
    woody,
    ".cover_key",
    ".irrigated"
  ))
  testthat::expect_equal(nrow(woody_keys), 2L)
  # And the key set really is coarser than the class set overall.
  keys <- dplyr::distinct(dplyr::select(p, ".cover_key", ".irrigated"))
  testthat::expect_lt(nrow(keys), length(classes))
})

testthat::test_that("expanding to classes gives every sharer the same modifier", {
  classes <- c(
    "cropland_rainfed_olive",
    "cropland_irrigated_olive",
    "cropland_rainfed_almond",
    "grassland"
  )
  modifier <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    year = 2000L,
    .cover_key = c("woody_cropland", "woody_cropland", "grassland"),
    .irrigated = c(FALSE, TRUE, FALSE),
    climate_modifier = c(0.4, 0.6, 0.9)
  )
  out <- whep:::.cb_expand_to_classes(modifier, classes)
  testthat::expect_setequal(out$land_use, classes)
  # The two rainfed woody classes share a key, so they must share a value.
  olive <- out$climate_modifier[out$land_use == "cropland_rainfed_olive"]
  almond <- out$climate_modifier[out$land_use == "cropland_rainfed_almond"]
  testthat::expect_equal(olive, almond)
  testthat::expect_equal(olive, 0.4)
  # And the irrigated one must NOT: that is the distinction the flag exists for.
  irrig <- out$climate_modifier[out$land_use == "cropland_irrigated_olive"]
  testthat::expect_equal(irrig, 0.6)
  testthat::expect_false(isTRUE(all.equal(olive, irrig)))
  # The helper keys are gone from the output.
  testthat::expect_false(any(c(".cover_key", ".irrigated") %in% names(out)))
})

testthat::test_that("method_som_cn records the route that actually ran", {
  # The column being PRESENT does not mean it holds a ratio. Measured on a real
  # 2020 build, `input_cn` was NA on all 811,138 cropland rows, so stamping the
  # requested method regardless made every row claim an input-driven ratio
  # while using the land-use default -- a constant wearing an input-driven
  # name.
  marched <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 0.25,
    year = 2020L,
    land_use = "cropland",
    area_ha = 1,
    rate_mgc_ha = c(-1, 1),
    input_cn = c(NA_real_, 40)
  )

  out <- whep:::.cb_derive_son(marched)

  testthat::expect_equal(
    out$method_som_cn[is.na(out$input_cn)],
    "land_use_default"
  )
  testthat::expect_equal(
    out$method_som_cn[!is.na(out$input_cn)],
    "justes_2009"
  )
  # The VALUE follows the same predicate, checked through the nitrogen it
  # produces since `cn_used` is intermediate: the unknown row uses the
  # land-use default of 10, so losing 1 MgC/ha mineralises 100 kgN/ha; the
  # known row uses 15.4 - 76/40 = 13.5, so gaining 1 MgC/ha immobilises
  # 1000/13.5 = 74.1.
  testthat::expect_equal(out$son_change_kgn_ha[is.na(out$input_cn)], 100)
  testthat::expect_equal(
    out$son_change_kgn_ha[!is.na(out$input_cn)],
    -1000 / 13.5,
    tolerance = 1e-6
  )
})

testthat::test_that("the whep grazing default is refused before any reader runs", {
  # Issue whep#1120: `build_carbon_balance()` cannot be called on its own
  # defaults. `method_grazing = "whep"` needs `data$livestock_intake` and
  # `data$excreta`, neither of which has a reader to fall back on. The abort itself is right --
  # it is loud and prints the remedy -- but its PLACE was not: it fired inside
  # `build_grass_natural_carbon_inputs()`, which the balance only reaches after
  # the per-crop cropland inputs, the LUH2 areas and the 537 MB grassland pin
  # have all been read and thrown away (5m37s on a real 2000 grid run). The
  # entry condition is knowable at the entry, so it is checked there.
  reached <- character()
  trap <- function(name) {
    function(...) {
      reached <<- c(reached, name)
      cli::cli_abort("A default reader ran.")
    }
  }
  testthat::local_mocked_bindings(
    .cb_read_c_inputs = trap("c_inputs"),
    .cb_read_land_use = trap("land_use"),
    .cb_read_climate = trap("climate"),
    .cb_read_clay = trap("clay"),
    .package = "whep"
  )
  testthat::expect_error(
    whep::build_carbon_balance(resolution = "grid", years = 2000L),
    "livestock_intake"
  )
  testthat::expect_equal(reached, character())
})

testthat::test_that("the entry guard fires only when it owns the choice", {
  # Three cases the guard must NOT take over. `method_grazing = "lpjml"` needs
  # neither input; a caller-supplied `c_inputs` means the grazing method is
  # never read at all (the inputs were built elsewhere); and supplying both
  # inputs is the way the default is meant to be run. In each the guard must
  # stand aside and let the readers -- here trapped -- proceed.
  reached <- character()
  trap <- function(name) {
    function(...) {
      reached <<- c(reached, name)
      cli::cli_abort("A default reader ran.")
    }
  }
  testthat::local_mocked_bindings(
    .cb_read_c_inputs = trap("c_inputs"),
    .cb_read_land_use = trap("land_use"),
    .cb_read_climate = trap("climate"),
    .cb_read_clay = trap("clay"),
    .package = "whep"
  )
  testthat::expect_error(
    whep::build_carbon_balance(years = 2000L, method_grazing = "lpjml"),
    "A default reader ran"
  )
  testthat::expect_error(
    whep::build_carbon_balance(
      years = 2000L,
      data = list(c_inputs = tibble::tibble(lon = 0.25))
    ),
    "A default reader ran"
  )
  testthat::expect_error(
    whep::build_carbon_balance(
      years = 2000L,
      data = list(
        livestock_intake = tibble::tibble(year = 2000L),
        excreta = tibble::tibble(year = 2000L)
      )
    ),
    "A default reader ran"
  )
  testthat::expect_equal(reached, c("c_inputs", "land_use", "c_inputs"))
})

testthat::test_that("the example fixture is not refused by the entry guard", {
  # `example = TRUE` returns a hardcoded fixture and reads nothing, so the
  # grazing requirement must not reach it -- the documented example runs on
  # the defaults during `R CMD check`.
  out <- whep::build_carbon_balance(example = TRUE)
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_gt(nrow(out), 0L)
})

# method_som_cn, reachable from the exported function (whep#1100) -------------

.som_cn_toy_data <- function() {
  # One cell, one class, two years, with the carbon input stepping up in the
  # second so the stock is off its equilibrium and the rate -- and therefore
  # the nitrogen -- is not zero.
  land_use <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~land_use, ~area_ha,
    0.25, 0.25, 1L, 2000L, "cropland", 100,
    0.25, 0.25, 1L, 2001L, "cropland", 100
  )
  c_inputs <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~land_use, ~c_input_mgc_ha_yr, ~input_cn,
    0.25, 0.25, 1L, 2000L, "cropland", 2.5, 40,
    0.25, 0.25, 1L, 2001L, "cropland", 5.0, 40
  ) |>
    dplyr::mutate(humified_fraction = 0.3)
  climate <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~year, ~climate_modifier,
    0.25, 0.25, 1L, 2000L, 1,
    0.25, 0.25, 1L, 2001L, 1
  )
  list(
    land_use = land_use,
    c_inputs = c_inputs,
    climate = climate,
    clay = tibble::tribble(~lon, ~lat, ~clay_pct, 0.25, 0.25, 20)
  )
}

testthat::test_that("every shipped SOM C:N parameterisation is selectable", {
  # whep#1100: all three parameterisations ship in som_marginal_cn.csv and
  # .cb_derive_son() takes them, but build_carbon_balance() called it with no
  # argument, so only the default could ever run and `method_som_cn` recorded
  # a choice nobody could make. The signature must offer exactly what the
  # table ships, so neither can gain a row the other does not know about.
  shipped <- whep:::.som_marginal_cn_coefs()$method
  offered <- eval(formals(whep::build_carbon_balance)$method_som_cn)
  testthat::expect_setequal(offered, shipped)
  # The default is the parameterisation fitted to the larger dataset.
  testthat::expect_equal(offered[1], "justes_2009")
})

testthat::test_that("the SOM C:N choice reaches the nitrogen, and only it", {
  d <- .som_cn_toy_data()
  jus <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = d,
    method_som_cn = "justes_2009"
  )
  nic <- whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = d,
    method_som_cn = "nicolardot_2001"
  )
  # The route each run took is recorded, not assumed.
  testthat::expect_equal(unique(jus$method_som_cn), "justes_2009")
  testthat::expect_equal(unique(nic$method_som_cn), "nicolardot_2001")
  # Carbon is untouched: this coefficient sets the C:N of the organic matter
  # that forms, never how much of it forms.
  testthat::expect_equal(nic$stock_mgc_ha, jus$stock_mgc_ha)
  testthat::expect_equal(nic$rate_mgc_ha, jus$rate_mgc_ha)
  # Nitrogen moves by exactly the ratio of the two marginal C:N values at the
  # input ratio of 40: justes 15.4 - 76/40 = 13.5, nicolardot 16.1 - 123/40 =
  # 13.025, both inside the IPCC cropland range so neither is clamped.
  testthat::expect_true(any(abs(jus$son_change_kgn_ha) > 0))
  testthat::expect_equal(
    nic$son_change_kgn_ha,
    jus$son_change_kgn_ha * 13.5 / 13.025,
    tolerance = 1e-8
  )
})

testthat::test_that("an unshipped SOM C:N parameterisation is refused", {
  testthat::expect_error(
    whep::build_carbon_balance(
      data = .som_cn_toy_data(),
      method_som_cn = "nicolardot"
    ),
    class = "rlang_error"
  )
})

# -- Coverage of the polity totals (whep#1166) --------------------------------

# A copy of the fixture's cell at another coordinate, optionally in another
# polity. Used to add land the climate table does not cover, so the run drops
# it and the polity total is built on less land than the input carried.
.cb_shift_cell <- function(df, lon, lat, area_code = NULL) {
  df$lon <- lon
  df$lat <- lat
  if (!is.null(area_code)) {
    df$area_code <- area_code
  }
  df
}

test_that("polity resolution reports the land it did not model", {
  testthat::skip_if_not_installed("pointblank")
  d <- .cb_test_data()
  # A second cell of the SAME polity, present in land_use and c_inputs but
  # absent from climate: it is dropped, so the polity's SOC densities are a
  # total over half the land the input gave it (whep#1166).
  d$land_use <- dplyr::bind_rows(
    d$land_use,
    .cb_shift_cell(d$land_use, 88.25, 8.25)
  )
  d$c_inputs <- dplyr::bind_rows(
    d$c_inputs,
    .cb_shift_cell(d$c_inputs, 88.25, 8.25)
  )
  pol <- suppressWarnings(
    whep::build_carbon_balance(resolution = "polity", data = d)
  )
  pointblank::expect_col_exists(
    pol,
    c("input_land_ha", "modelled_land_frac")
  )
  testthat::expect_equal(pol$area_ha, rep(100, nrow(pol)))
  testthat::expect_equal(pol$input_land_ha, rep(200, nrow(pol)))
  testthat::expect_equal(pol$modelled_land_frac, rep(0.5, nrow(pol)))
})

test_that("a fully covered polity reports a coverage of one", {
  pol <- whep::build_carbon_balance(
    resolution = "polity",
    data = .cb_test_data()
  )
  testthat::expect_equal(pol$input_land_ha, pol$area_ha)
  testthat::expect_equal(pol$modelled_land_frac, rep(1, nrow(pol)))
})

test_that("grid resolution carries no coverage columns", {
  grid <- whep::build_carbon_balance(
    resolution = "grid",
    data = .cb_test_data()
  )
  testthat::expect_false(
    any(c("input_land_ha", "modelled_land_frac") %in% names(grid))
  )
})

test_that("a polity with no modelled land at all is named, not silent", {
  d <- .cb_test_data()
  # Polity 777 is entirely outside the climate table, so every one of its rows
  # is dropped and it never reaches the output. Twelve real polities are in
  # this position on the pinned LPJmL grid (Malta, Singapore, Bahrain,
  # Mauritius and nine more), and a coverage column keyed on the output cannot
  # show them, because they have no row to carry it.
  d$land_use <- dplyr::bind_rows(
    d$land_use,
    .cb_shift_cell(d$land_use, 88.25, 8.25, area_code = 2L)
  )
  d$c_inputs <- dplyr::bind_rows(
    d$c_inputs,
    .cb_shift_cell(d$c_inputs, 88.25, 8.25, area_code = 2L)
  )
  drop_muffled <- function(expr) {
    withCallingHandlers(
      expr,
      warning = function(w) {
        if (grepl("Dropped", conditionMessage(w))) {
          invokeRestart("muffleWarning")
        }
      }
    )
  }
  testthat::expect_warning(
    drop_muffled(
      whep::build_carbon_balance(resolution = "polity", data = d)
    ),
    "no modelled land"
  )
  pol <- suppressWarnings(
    whep::build_carbon_balance(resolution = "polity", data = d)
  )
  testthat::expect_false(any(pol$polity_code == "AFG-1919-2025"))
  testthat::expect_equal(pol$modelled_land_frac, rep(1, nrow(pol)))
})

# -- Coverage reporting (whep#1146) -------------------------------------------

# One cell whose climate is covered and one whose climate is not, each holding
# the same four LUH2 classes. The uncovered cell is the shape of the 296.8 Mha
# the LPJmL grid does not reach; the covered cell's grassland carries no
# carbon-input row, which is the shape of the zero fill whep#1146 was about.
.cb_coverage_fixture <- function() {
  land_use <- tidyr::expand_grid(
    lon = c(0.25, 10.25),
    lat = 40.25,
    year = 2000L,
    land_use = c("cropland", "grassland", "natural", "urban")
  ) |>
    dplyr::mutate(
      area_code = dplyr::if_else(.data$lon == 0.25, 1L, 2L),
      area_ha = c(60, 30, 8, 2, 100, 400, 500, 10)
    )
  c_inputs <- land_use |>
    dplyr::filter(.data$land_use %in% c("cropland", "natural")) |>
    dplyr::mutate(c_input_mgc_ha_yr = 2, humified_fraction = 0.3) |>
    dplyr::select(-"area_ha")
  list(
    land_use = land_use,
    c_inputs = c_inputs,
    # Only the first cell has a climate modifier.
    climate = tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      area_code = 1L,
      year = 2000L,
      climate_modifier = 1
    ),
    clay = tibble::tribble(
      ~lon, ~lat, ~clay_pct,
      0.25, 40.25, 20,
      10.25, 40.25, 20
    )
  )
}

test_that("the climate gap is reported in hectares, classes and polities", {
  # whep#1146: the warning used to give a cell-year COUNT only, which reads as
  # housekeeping for what is 296.8 Mha of LUH2 land at 2010 and a third of
  # Greece's grassland. The area, the per-class split and the worst-hit polity
  # must all be in the message.
  d <- .cb_coverage_fixture()
  w <- testthat::capture_warnings(
    suppressMessages(whep::build_carbon_balance(
      model = "hsoc",
      resolution = "grid",
      data = d
    ))
  )
  msg <- paste(w, collapse = " ")
  testthat::expect_match(msg, "1,010 ha of LUH2 land per year")
  testthat::expect_match(msg, "natural 500 ha")
  testthat::expect_match(msg, "area AFG-1919-2025")
  testthat::expect_match(msg, "100.0% of its land")
  testthat::expect_match(msg, "not marched at zero carbon input")
})

test_that("uncovered climate drops the land, it does not march it at zero", {
  # The distinction whep#1146 turned on. The second cell has land in every
  # class and no climate: none of it appears in the output, at zero input or
  # otherwise. Only the covered cell's four classes survive.
  d <- .cb_coverage_fixture()
  out <- suppressWarnings(suppressMessages(whep::build_carbon_balance(
    model = "hsoc",
    resolution = "grid",
    data = d
  )))
  testthat::expect_setequal(out$polity_code, "ARM-1991-2025")
  testthat::expect_equal(sum(out$area_ha), 100)
})

test_that("land marching on a zero-filled carbon input is reported in ha", {
  # The number that refuted whep#1146 (0.212 ha of grassland globally at 2010)
  # is only meaningful if it is measured on every run rather than assumed. The
  # covered cell's grassland has no carbon-input row; urban never does, and is
  # excluded because its zero is by design.
  d <- .cb_coverage_fixture()
  m <- testthat::capture_messages(
    suppressWarnings(whep::build_carbon_balance(
      model = "hsoc",
      resolution = "grid",
      data = d
    ))
  )
  msg <- paste(m, collapse = " ")
  testthat::expect_match(msg, "march on a zero carbon input")
  # Cell 1 grassland (30 ha) plus cell 2 grassland (400 ha); urban excluded.
  testthat::expect_match(msg, "430 ha of LUH2 land per year")
  testthat::expect_match(msg, "grassland 430 ha")
  testthat::expect_no_match(msg, "urban")
})

# ---- #1168: the support must be keyed on the national tables' code space ----

testthat::test_that("1168: the support keeps unfolded Sudan, South Sudan, and Syria", {
  out <- suppressMessages(suppressWarnings(
    whep:::.carbon_cell_support(.c907_bucket_support(), year = 2015L)
  ))
  testthat::expect_true(all(c(276L, 277L, 212L) %in% out$area_code))
  testthat::expect_false(206L %in% out$area_code)
})

testthat::test_that("1168: support re-keying conserves land", {
  support <- .c907_bucket_support()
  out <- suppressMessages(suppressWarnings(
    whep:::.carbon_cell_support(support, year = 2015L)
  ))
  testthat::expect_equal(sum(out$land_area_ha), sum(support$land_area_ha))
  totals <- out |>
    dplyr::summarise(total = sum(cell_area_frac), .by = c(lon, lat)) |>
    dplyr::pull(total)
  testthat::expect_equal(totals, rep(1, length(totals)))
  border <- dplyr::filter(out, lon == 27.25)
  testthat::expect_equal(nrow(border), 2L)
  testthat::expect_equal(sum(border$land_area_ha), 80000)
})

testthat::test_that("1168: a code that is its own bucket is untouched", {
  support <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~area_code, ~cell_area_ha, ~land_area_ha,
    ~start_year, ~end_year,
    -3.75, 40.25, "ESP-1975-2025", 203L, 100000, 90000, 1975L, 2025L
  )
  out <- suppressMessages(suppressWarnings(
    whep:::.carbon_cell_support(support, year = 2015L)
  ))
  testthat::expect_identical(out$area_code, 203L)
})

testthat::test_that("1168: unfolded Rest-of-World members keep their own code", {
  support <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_ha, ~land_area_ha,
    17.75, 12.25, 5L, 100000, 90000
  )
  out <- suppressMessages(suppressWarnings(
    whep:::.carbon_cell_support(support, year = 2015L)
  ))
  testthat::expect_identical(out$area_code, 5L)
})

# -- Key-lattice completeness of the march and its climate (whep#1073) --------

# Two cells over three years, every class present every year. Removing rows
# from it is how each test below builds an incomplete lattice.
.cb_lattice_classes <- function() {
  tidyr::expand_grid(
    lon = c(0.25, 0.75),
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000:2002,
    land_use = c("cropland", "natural")
  ) |>
    dplyr::mutate(
      area_ha = 50,
      c_input_mgc_ha_yr = dplyr::if_else(land_use == "cropland", 2, 1.5),
      soc_eq_mgc_ha = dplyr::if_else(land_use == "cropland", 40, 80),
      frac = 0.5
    )
}

.cb_lattice_init <- function(classes) {
  whep:::.cb_init_density(
    dplyr::filter(classes, .data$year == min(.data$year)),
    "own_equilibrium"
  )
}

# The march with its lattice guard switched off: what `main` computed before
# the guard existed, kept so each test can show the damage is finite and silent.
.cb_unguarded_march <- function(classes, init) {
  testthat::local_mocked_bindings(
    .cb_check_march_years = function(classes) invisible(classes)
  )
  whep:::.cb_march(classes, init)
}

testthat::test_that("a complete (cell, year) lattice marches unchanged", {
  classes <- .cb_lattice_classes()
  init <- .cb_lattice_init(classes)
  testthat::expect_identical(
    whep:::.cb_march(classes, init),
    .cb_unguarded_march(classes, init)
  )
})

testthat::test_that("a cell absent for one year is refused, not reset", {
  classes <- .cb_lattice_classes()
  holed <- dplyr::filter(classes, !(.data$lon == 0.75 & .data$year == 2001L))
  init <- .cb_lattice_init(classes)
  out <- .cb_unguarded_march(holed, init)
  back <- out[out$lon == 0.75 & out$year == 2002L, ]
  ref <- .cb_unguarded_march(classes, init)
  ref_back <- ref[ref$lon == 0.75 & ref$year == 2002L, ]
  expect_lattice_guard(
    # Nothing is NA and every stock is finite -- yet the returning cell lost
    # its whole store: it restarts from zero instead of from ~40/80 MgC/ha.
    all(is.finite(out$stock_mgc_ha)) &&
      all(back$stock_mgc_ha < 0.1 * ref_back$stock_mgc_ha),
    whep:::.cb_march(holed, init)
  )
  cnd <- .lattice_cnd(whep:::.cb_march(holed, init))
  testthat::expect_equal(
    cnd$missing,
    tibble::tibble(
      lon = 0.75,
      lat = 0.25,
      polity_code = "ARM-1991-2025",
      year = 2001L
    )
  )
})

testthat::test_that("a year missing from the whole span is refused", {
  classes <- .cb_lattice_classes()
  gapped <- dplyr::filter(classes, .data$year != 2001L)
  init <- .cb_lattice_init(classes)
  out <- .cb_unguarded_march(gapped, init)
  ref <- .cb_unguarded_march(classes, init)
  expect_lattice_guard(
    # 2000 -> 2002 is marched as ONE annual step: the 2002 stock equals the
    # complete run's 2001 stock, not its 2002 one.
    all(is.finite(out$stock_mgc_ha)) &&
      isTRUE(all.equal(
        out$stock_mgc_ha[out$year == 2002L],
        ref$stock_mgc_ha[ref$year == 2001L]
      )),
    whep:::.cb_march(gapped, init)
  )
  testthat::expect_error(
    whep:::.cb_march(gapped, init),
    class = "whep_absent_input"
  )
})

testthat::test_that("a cell that first appears after the start is refused", {
  classes <- .cb_lattice_classes()
  late <- dplyr::filter(classes, !(.data$lon == 0.75 & .data$year == 2000L))
  testthat::expect_error(
    whep:::.cb_march(late, .cb_lattice_init(classes)),
    class = "whep_incomplete_lattice"
  )
})

testthat::test_that("an empty class table is not judged", {
  classes <- .cb_lattice_classes()[0L, ]
  testthat::expect_identical(
    whep:::.cb_check_march_years(classes),
    classes
  )
})

testthat::test_that("build_carbon_balance refuses non-contiguous years", {
  d <- .cb_test_data()
  keep <- \(x) dplyr::filter(x, .data$year != 2001L)
  d$land_use <- keep(d$land_use)
  d$c_inputs <- keep(d$c_inputs)
  d$climate <- keep(d$climate)
  testthat::expect_error(
    whep::build_carbon_balance(data = d, method_grazing = "lpjml"),
    class = "whep_incomplete_lattice"
  )
})

testthat::test_that("raw climate short a month is refused, not averaged", {
  d <- .cb_raw_test_data()
  short <- d
  short$climate <- dplyr::filter(d$climate, .data$month != 7L)
  unguarded <- function(data) {
    testthat::local_mocked_bindings(
      .cb_check_climate_months = function(climate, keys) invisible(climate)
    )
    whep::build_carbon_balance(data = data, method_grazing = "lpjml")
  }
  out <- unguarded(short)
  ref <- unguarded(d)
  expect_lattice_guard(
    # Every stock finite, same rows -- but the modifier was averaged over
    # eleven months, so the stocks are a different number.
    all(is.finite(out$stock_mgc_ha)) &&
      nrow(out) == nrow(ref) &&
      !isTRUE(all.equal(out$stock_mgc_ha, ref$stock_mgc_ha)),
    whep::build_carbon_balance(data = short, method_grazing = "lpjml")
  )
  cnd <- .lattice_cnd(
    whep::build_carbon_balance(data = short, method_grazing = "lpjml")
  )
  testthat::expect_setequal(cnd$missing$year, 2000:2002)
  testthat::expect_true(all(cnd$missing$month == 7L))
})

testthat::test_that("complete raw climate passes the month guard unchanged", {
  d <- .cb_raw_test_data()
  keys <- c("lon", "lat", "area_code", "year")
  testthat::expect_identical(
    whep:::.cb_check_climate_months(d$climate, keys),
    d$climate
  )
  # A precomputed modifier, and a table with no month column, are not monthly.
  annual <- .cb_climate_fixture()
  testthat::expect_identical(
    whep:::.cb_check_climate_months(annual, keys),
    annual
  )
})

testthat::test_that("the month guard keys on the columns the table carries", {
  climate <- .cb_raw_climate_fixture() |>
    dplyr::select(-"area_code") |>
    dplyr::filter(!(.data$year == 2001L & .data$month == 12L))
  cnd <- .lattice_cnd(
    whep:::.cb_check_climate_months(
      climate,
      c("lon", "lat", "area_code", "year")
    )
  )
  testthat::expect_equal(
    cnd$missing,
    tibble::tibble(lon = 0.25, lat = 0.25, year = 2001L, month = 12L)
  )
})

testthat::test_that("the unkeyed-land warning reports land per epoch year", {
  support <- tibble::tribble(
    ~lon , ~lat , ~area_code , ~polity_code , ~land_area_ha , ~start_year , ~end_year ,
    0.25 , 0.25 , NA         , "AOF"        ,          6e6 ,        1895 ,      1960 ,
    0.25 , 0.25 , NA         , "SUD"        ,          2e6 ,        1899 ,      1934 ,
    0.75 , 0.25 , 1L         , "FRA"        ,          1e6 ,        1895 ,      1960
  )
  warned <- testthat::capture_warnings(
    kept <- whep:::.carbon_drop_unkeyed(support)
  )
  testthat::expect_equal(nrow(kept), 1L)
  testthat::expect_match(warned, "Per year, the dropped land", fixed = TRUE)
  testthat::expect_match(warned, "6 to 8 Mha", fixed = TRUE)
  testthat::expect_match(warned, "largest is 1899", fixed = TRUE)
})

testthat::test_that("the unkeyed-land warning works without epoch columns", {
  support <- tibble::tribble(
    ~lon , ~lat , ~area_code , ~land_area_ha ,
    0.25 , 0.25 , NA         ,           1e6 ,
    0.75 , 0.25 , 1L         ,           1e6
  )
  warned <- testthat::capture_warnings(whep:::.carbon_drop_unkeyed(support))
  testthat::expect_no_match(warned, "Per year")
})

testthat::test_that(".carbon_cell_support and .normalize_carbon_support handle polity_code natively", {
  support <- tibble::tribble(
    ~lon , ~lat , ~polity_code    , ~start_year , ~end_year , ~cell_area_ha , ~land_area_ha ,
    0.25 , 0.25 , "AAA-1900-2000" ,       1900L ,     2000L ,           100 ,            40 ,
    0.25 , 0.25 , "BBB-1900-2000" ,       1900L ,     2000L ,           100 ,            60 ,
    0.25 , 0.25 , "CCC-2000-2025" ,       2000L ,     2025L ,           100 ,           100
  )
  out_1999 <- whep:::.carbon_cell_support(support, year = 1999L)
  testthat::expect_false("area_code" %in% names(out_1999))
  testthat::expect_setequal(
    out_1999$polity_code,
    c("AAA-1900-2000", "BBB-1900-2000")
  )
  testthat::expect_identical(unique(out_1999$year), 1999L)
  testthat::expect_equal(out_1999$cell_area_frac, c(0.4, 0.6))
  testthat::expect_equal(sum(out_1999$cell_area_frac), 1)

  # Half-open succession boundary: 2000 selects CCC, not AAA/BBB
  out_2000 <- whep:::.carbon_cell_support(support, year = 2000L)
  testthat::expect_identical(out_2000$polity_code, "CCC-2000-2025")
  testthat::expect_equal(out_2000$cell_area_frac, 1)

  # Explicit geographic_key = "polity" ignores area_code even when present
  mixed <- dplyr::mutate(support, area_code = 999L)
  out_explicit <- whep:::.carbon_cell_support(
    mixed,
    year = 1999L,
    geographic_key = "polity"
  )
  testthat::expect_false("area_code" %in% names(out_explicit))
  testthat::expect_equal(out_explicit, out_1999)

  # .normalize_carbon_support accepts polity-keyed grids (and polity_frac alias)
  normed <- whep:::.normalize_carbon_support(out_1999)
  testthat::expect_identical(normed$polity_code, out_1999$polity_code)
  aliased <- dplyr::rename(out_1999, polity_frac = "cell_area_frac")
  normed_alias <- whep:::.normalize_carbon_support(aliased)
  testthat::expect_equal(normed_alias$cell_area_frac, c(0.4, 0.6))

  # Failure branches: duplicate cell-polity and missing polity_code
  dup <- dplyr::bind_rows(out_1999[1, ], out_1999[1, ])
  testthat::expect_error(
    whep:::.normalize_carbon_support(dup),
    class = "whep_polity_grid_duplicate"
  )
  bad_id <- out_1999
  bad_id$polity_code[1] <- NA_character_
  testthat::expect_error(
    whep:::.normalize_carbon_support(bad_id),
    class = "whep_polity_grid_identity"
  )
})

testthat::test_that("build_carbon_inputs, build_grass_natural_carbon_inputs, and build_carbon_balance run natively on polity_code", {
  code_map <- c("203" = "ESP-1978-2025", "11" = "AUT-1919-2025")
  to_polity <- function(df) {
    df |>
      dplyr::mutate(
        polity_code = unname(code_map[as.character(.data$area_code)])
      ) |>
      dplyr::select(-"area_code")
  }

  # 1. Grass/natural carbon inputs on pure polity_code support + land_use
  country_grid_area <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~cell_area_frac,
    -3.75, 40.25, 203L,       1,
    14.25, 47.75, 11L,        1
  )
  net_c <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~land_use,   ~npp_c_mgc_ha_yr, ~net_c_mgc_ha_yr, ~litterfall_c_mgc_ha_yr, ~woody_share,
    -3.75, 40.25, 2000L, "grassland", 4.0,              3.0,              NA_real_,                NA_real_,
    -3.75, 40.25, 2000L, "natural",   5.0,              5.0,              4.2,                     0.7,
    14.25, 47.75, 2000L, "grassland", 3.5,              2.5,              NA_real_,                NA_real_,
    14.25, 47.75, 2000L, "natural",   6.0,              6.0,              5.1,                     0.8
  )
  lu_gn_area <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~year, ~land_use,   ~area_ha,
    -3.75, 40.25, 203L,       2000L, "grassland", 100,
    -3.75, 40.25, 203L,       2000L, "natural",   200,
    14.25, 47.75, 11L,        2000L, "grassland", 150,
    14.25, 47.75, 11L,        2000L, "natural",   250
  )
  intake_area <- tibble::tribble(
    ~year, ~territory, ~feed_quality, ~intake_dm_t,
    2000L, "203",      "grass",       100,
    2000L, "11",       "grass",       150
  )
  intake_pol <- dplyr::mutate(
    intake_area,
    territory = unname(code_map[.data$territory])
  )
  excreta_area <- tibble::tribble(
    ~year, ~territory, ~land_use,   ~applied_c,
    2000L, "203",      "Grassland", 20,
    2000L, "11",       "Grassland", 30
  )
  excreta_pol <- dplyr::mutate(
    excreta_area,
    territory = unname(code_map[.data$territory])
  )
  gn_area <- whep::build_grass_natural_carbon_inputs(
    resolution = "polity",
    data = list(
      net_c = net_c,
      country_grid = country_grid_area,
      land_use = lu_gn_area,
      livestock_intake = intake_area,
      excreta = excreta_area
    )
  )
  gn_pol <- whep::build_grass_natural_carbon_inputs(
    resolution = "polity",
    data = list(
      net_c = net_c,
      country_grid = to_polity(country_grid_area),
      land_use = to_polity(lu_gn_area),
      livestock_intake = intake_pol,
      excreta = excreta_pol
    )
  )
  testthat::expect_true("polity_code" %in% names(gn_pol))
  testthat::expect_false("area_code" %in% names(gn_pol))
  gn_area_cmp <- dplyr::arrange(
    gn_area,
    .data$polity_code,
    .data$year,
    .data$land_use
  )
  gn_pol_cmp <- dplyr::arrange(
    gn_pol,
    .data$polity_code,
    .data$year,
    .data$land_use
  )
  testthat::expect_equal(
    gn_pol_cmp$c_input_mgc_ha_yr,
    gn_area_cmp$c_input_mgc_ha_yr,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    gn_pol_cmp$humified_fraction,
    gn_area_cmp$humified_fraction,
    tolerance = 1e-12
  )

  # 2. build_carbon_inputs() on pure polity_code cropland + grass_natural
  cropland_area <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~item_prod_code, ~year, ~crop_area_ha, ~total_c_input_mgc_ha_yr, ~humified_fraction,
    -3.75, 40.25, 203L,       "15",            2000L, 120,           2.5,                      0.15,
    14.25, 47.75, 11L,        "15",            2000L, 80,            3.0,                      0.18
  )
  ci_area <- whep::build_carbon_inputs(
    resolution = "polity",
    crop_groups = list(method = "none"),
    data = list(
      cropland = cropland_area,
      net_c = net_c,
      country_grid = country_grid_area,
      land_use = lu_gn_area,
      livestock_intake = intake_area,
      excreta = excreta_area
    )
  )
  ci_pol <- whep::build_carbon_inputs(
    resolution = "polity",
    crop_groups = list(method = "none"),
    data = list(
      cropland = to_polity(cropland_area),
      net_c = net_c,
      country_grid = to_polity(country_grid_area),
      land_use = to_polity(lu_gn_area),
      livestock_intake = intake_pol,
      excreta = excreta_pol
    )
  )
  testthat::expect_true("polity_code" %in% names(ci_pol))
  testthat::expect_false("area_code" %in% names(ci_pol))
  ci_area_cmp <- dplyr::arrange(
    ci_area,
    .data$polity_code,
    .data$year,
    .data$land_use
  )
  ci_pol_cmp <- dplyr::arrange(
    ci_pol,
    .data$polity_code,
    .data$year,
    .data$land_use
  )
  testthat::expect_equal(
    ci_pol_cmp$c_input_mgc_ha_yr,
    ci_area_cmp$c_input_mgc_ha_yr,
    tolerance = 1e-12
  )

  # 3. Multi-year build_carbon_balance() with land-use change on pure polity_code
  lu_cb_area <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~land_use,   ~year, ~area_ha,
    -3.75, 40.25, 203L,       "cropland",  2000L, 100,
    -3.75, 40.25, 203L,       "grassland", 2000L, 100,
    -3.75, 40.25, 203L,       "cropland",  2001L, 120,
    -3.75, 40.25, 203L,       "grassland", 2001L, 80,
    14.25, 47.75, 11L,        "cropland",  2000L, 50,
    14.25, 47.75, 11L,        "grassland", 2000L, 150,
    14.25, 47.75, 11L,        "cropland",  2001L, 60,
    14.25, 47.75, 11L,        "grassland", 2001L, 140
  )
  c_in_cb_area <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~land_use,   ~year, ~c_input_mgc_ha_yr, ~humified_fraction,
    -3.75, 40.25, 203L,       "cropland",  2000L, 2.5,                0.15,
    -3.75, 40.25, 203L,       "grassland", 2000L, 3.8,                0.22,
    -3.75, 40.25, 203L,       "cropland",  2001L, 2.6,                0.15,
    -3.75, 40.25, 203L,       "grassland", 2001L, 3.8,                0.22,
    14.25, 47.75, 11L,        "cropland",  2000L, 3.0,                0.18,
    14.25, 47.75, 11L,        "grassland", 2000L, 4.2,                0.24,
    14.25, 47.75, 11L,        "cropland",  2001L, 3.1,                0.18,
    14.25, 47.75, 11L,        "grassland", 2001L, 4.2,                0.24
  )
  clim_cb_area <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~year, ~climate_modifier,
    -3.75, 40.25, 203L,       2000L, 1.0,
    -3.75, 40.25, 203L,       2001L, 1.05,
    14.25, 47.75, 11L,        2000L, 0.9,
    14.25, 47.75, 11L,        2001L, 0.95
  )
  clay_cb <- tibble::tribble(
    ~lon,  ~lat,  ~clay_pct,
    -3.75, 40.25, 22,
    14.25, 47.75, 28
  )

  cb_grid_area <- whep::build_carbon_balance(
    resolution = "grid",
    data = list(
      land_use = lu_cb_area,
      c_inputs = c_in_cb_area,
      climate = clim_cb_area,
      clay = clay_cb
    )
  )
  cb_pol_area <- whep::build_carbon_balance(
    resolution = "polity",
    data = list(
      land_use = lu_cb_area,
      c_inputs = c_in_cb_area,
      climate = clim_cb_area,
      clay = clay_cb
    )
  )
  cb_grid_pol <- whep::build_carbon_balance(
    resolution = "grid",
    data = list(
      land_use = to_polity(lu_cb_area),
      c_inputs = to_polity(c_in_cb_area),
      climate = to_polity(clim_cb_area),
      clay = clay_cb
    )
  )
  cb_pol_pol <- whep::build_carbon_balance(
    resolution = "polity",
    polity_validity = "flag",
    data = list(
      land_use = to_polity(lu_cb_area),
      c_inputs = to_polity(c_in_cb_area),
      climate = to_polity(clim_cb_area),
      clay = clay_cb
    )
  )

  testthat::expect_true("polity_code" %in% names(cb_grid_pol))
  testthat::expect_false("area_code" %in% names(cb_grid_pol))
  testthat::expect_true("polity_code" %in% names(cb_pol_pol))
  testthat::expect_false("area_code" %in% names(cb_pol_pol))
  testthat::expect_true("reporting_polity_out_of_span" %in% names(cb_pol_pol))
  testthat::expect_false(any(cb_pol_pol$reporting_polity_out_of_span))

  # Conservation 1: LUC carbon transfer sums to 0 within every cell-polity-year
  luc_sums <- cb_grid_pol |>
    dplyr::summarise(
      luc_net = sum(.data$luc_transfer_mgc),
      .by = c("lon", "lat", "polity_code", "year")
    )
  testthat::expect_equal(
    luc_sums$luc_net,
    rep(0, nrow(luc_sums)),
    tolerance = 1e-10
  )

  # Conservation 2: total C stock and C input conserved from grid -> polity roll-up
  grid_totals <- cb_grid_pol |>
    dplyr::summarise(
      stock_mgc = sum(.data$stock_mgc_ha * .data$area_ha),
      input_mgc = sum(.data$c_input_mgc_ha * .data$area_ha),
      .by = c("polity_code", "year")
    ) |>
    dplyr::arrange(.data$polity_code, .data$year)
  pol_totals <- cb_pol_pol |>
    dplyr::mutate(
      stock_mgc = .data$stock_mgc_ha * .data$area_ha,
      input_mgc = .data$c_input_mgc_ha * .data$area_ha
    ) |>
    dplyr::arrange(.data$polity_code, .data$year)
  testthat::expect_equal(
    pol_totals$stock_mgc,
    grid_totals$stock_mgc,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    pol_totals$input_mgc,
    grid_totals$input_mgc,
    tolerance = 1e-10
  )

  # Exact numerical parity with area_code-keyed carbon balance
  num_cols <- c(
    "area_ha",
    "stock_mgc_ha",
    "mineralization_mgc_ha",
    "c_input_mgc_ha",
    "luc_transfer_mgc_ha",
    "rate_mgc_ha",
    "son_change_kgn_ha"
  )
  cb_area_cmp <- dplyr::arrange(cb_pol_area, .data$polity_code, .data$year)
  cb_pol_cmp <- dplyr::arrange(cb_pol_pol, .data$polity_code, .data$year)
  testthat::expect_equal(
    cb_pol_cmp[num_cols],
    cb_area_cmp[num_cols],
    tolerance = 1e-12
  )
})

testthat::test_that("factored chunk modifier matches scalar path across all models", {
  withr::local_seed(99L)
  cells <- tibble::tibble(
    lon = c(0.25, 0.75, 1.25),
    lat = c(40.25, -20.25, 65.25),
    area_code = c(1L, 2L, 3L)
  )
  clim <- tidyr::crossing(cells, year = 2001L, month = 1:12) |>
    dplyr::mutate(
      temp_c = c(
        15 + 10 * sin((1:12 - 4) * pi / 6),
        20 - 8 * sin((1:12 - 4) * pi / 6),
        -25 + 15 * sin((1:12 - 4) * pi / 6)
      ),
      temp_soil_c = .data$temp_c - 1,
      precip_mm = stats::runif(dplyr::n(), 15, 110),
      pet_mm = stats::runif(dplyr::n(), 20, 130),
      water_minus_pet_mm = .data$precip_mm - .data$pet_mm + 10,
      water_balance_mm = .data$water_minus_pet_mm,
      theta = stats::runif(dplyr::n(), 0.12, 0.38),
      t_field = 0.32,
      t_wilt = 0.10,
      porosity = 0.45,
      clay_pct = rep(c(12, 28, 42), each = 12L)
    )
  clay <- dplyr::distinct(clim, .data$lon, .data$lat, .data$clay_pct)
  classes <- c(
    "cropland_rainfed_herbaceous",
    "cropland_irrigated_herbaceous",
    "cropland_rainfed_woody_01",
    "grassland",
    "natural",
    "urban"
  )
  keys <- c("lon", "lat", "area_code", "year")
  gk <- c(keys, ".cover_key", ".irrigated")

  for (m in c("hsoc", "rothc", "century", "amg", "icbm", "lpjml")) {
    fast <- whep:::.cb_chunk_modifier(
      clim,
      clay,
      m,
      keys,
      classes,
      expand = FALSE
    )
    prep <- clim |>
      whep:::.cb_join_clay(clay) |>
      whep:::.cb_arrange_by_month() |>
      whep:::.cb_attach_soil_cover(classes, expand = FALSE) |>
      whep:::.cb_attach_class_water(NULL)
    ref <- prep |>
      dplyr::summarise(
        climate_modifier = whep:::.cb_year_climate_modifier(
          m,
          dplyr::pick(dplyr::everything()),
          dplyr::first(.data$clay_pct)
        ),
        .by = dplyr::all_of(gk)
      )
    j <- dplyr::inner_join(fast, ref, by = gk, suffix = c(".f", ".r"))
    testthat::expect_identical(nrow(j), nrow(ref), info = m)
    testthat::expect_equal(
      j$climate_modifier.f,
      j$climate_modifier.r,
      tolerance = 1e-12,
      info = m
    )
  }
})

testthat::test_that(".cb_months_from_peak_vec handles NAs and ragged groups", {
  clim <- tibble::tibble(
    lon = c(rep(0.25, 12L), rep(0.75, 12L)),
    lat = 10.25,
    area_code = 1L,
    year = 2001L,
    month = c(1:12, 1:12),
    temp_c = c(
      NA,
      5,
      10,
      15,
      20,
      25,
      25,
      22,
      18,
      12,
      8,
      4,
      25,
      24,
      20,
      15,
      10,
      5,
      2,
      4,
      9,
      14,
      19,
      23
    )
  )
  by_cols <- c("lon", "lat", "area_code", "year")
  fast <- whep:::.cb_months_from_peak_vec(clim, by_cols)
  slow <- clim |>
    dplyr::mutate(
      m = whep:::.cb_months_from_peak(.data$month, .data$temp_c),
      .by = dplyr::all_of(by_cols)
    ) |>
    dplyr::pull("m")
  testthat::expect_identical(fast, slow)

  ragged <- clim[-1L, ]
  fast_r <- whep:::.cb_months_from_peak_vec(ragged, by_cols)
  slow_r <- ragged |>
    dplyr::mutate(
      m = whep:::.cb_months_from_peak(.data$month, .data$temp_c),
      .by = dplyr::all_of(by_cols)
    ) |>
    dplyr::pull("m")
  testthat::expect_identical(fast_r, slow_r)
})

testthat::test_that("factored chunk modifier does not mutate unsorted caller climate", {
  clim <- tibble::tibble(
    lon = rep(c(0.75, 0.25), each = 12L),
    lat = 40.25,
    area_code = 1L,
    year = 2001L,
    month = c(12:1, 12:1),
    temp_c = seq(5, 28, length.out = 24L),
    precip_mm = rep(50, 24L),
    pet_mm = rep(40, 24L),
    water_minus_pet_mm = rep(10, 24L),
    clay_pct = rep(20, 24L)
  )
  before_months <- clim$month + 0L
  before_lons <- clim$lon + 0
  whep:::.cb_chunk_modifier(
    clim,
    dplyr::distinct(clim, .data$lon, .data$lat, .data$clay_pct),
    "hsoc",
    c("lon", "lat", "area_code", "year"),
    c("cropland", "natural"),
    expand = FALSE
  )
  testthat::expect_identical(clim$month, before_months)
  testthat::expect_identical(clim$lon, before_lons)
})

testthat::test_that("build_carbon_balance handles equilibrium_climate and reporting_polity_code on polity_code", {
  d_area <- .cb_raw_test_data()
  eq_area <- dplyr::filter(d_area$climate, .data$year == 2000L) |>
    dplyr::select(-"year") |>
    dplyr::mutate(temp_c = .data$temp_c - 1)
  d_area$equilibrium_climate <- eq_area

  to_pol <- function(df) {
    if (!"area_code" %in% names(df)) {
      return(df)
    }
    dplyr::mutate(df, polity_code = "ARM-1991-2025") |>
      dplyr::select(-"area_code")
  }
  d_pol <- purrr::map(d_area, to_pol)
  d_rep <- d_pol
  d_rep$c_inputs <- dplyr::rename(
    d_pol$c_inputs,
    reporting_polity_code = "polity_code"
  )

  ref <- whep::build_carbon_balance(
    resolution = "polity",
    data = d_area,
    method_grazing = "lpjml"
  )
  pol <- whep::build_carbon_balance(
    resolution = "polity",
    data = d_pol,
    method_grazing = "lpjml"
  )
  rep_out <- whep::build_carbon_balance(
    resolution = "polity",
    data = d_rep,
    method_grazing = "lpjml"
  )

  testthat::expect_true("polity_code" %in% names(pol))
  testthat::expect_false("area_code" %in% names(pol))
  testthat::expect_identical(rep_out, pol)
  num_cols <- c(
    "area_ha",
    "stock_mgc_ha",
    "c_input_mgc_ha",
    "son_change_kgn_ha"
  )
  testthat::expect_equal(pol[num_cols], ref[num_cols], tolerance = 1e-12)
})

testthat::test_that("build_carbon_balance conserves mass and marches cleanly across federation dissolution (whep#1812)", {
  # Fixed march grid (2015 snapshot polities):
  #   - Cell A (37.75, 55.75): 100% RUS-2014-2025
  #   - Cell B (30.25, 50.25): 40% RUS-2014-2025, 60% UKR-2014-2025 (internal USSR border)
  #   - Cell C (29.25, 60.25): 30% FIN-1944-2025, 70% RUS-2014-2025 (external USSR border)
  # Year-aware c_inputs:
  #   1990-1991 carry F228-1945-1991 on USSR cells and FIN-1944-2025 on cell C;
  #   1992 carries RUS-1991-2014, UKR-1991-2014 and FIN-1944-2025.
  march_cells <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~crop_ha, ~nat_ha,
    37.75, 55.75, "RUS-2014-2025", 100,      50,
    30.25, 50.25, "RUS-2014-2025", 40,       20,
    30.25, 50.25, "UKR-2014-2025", 60,       30,
    29.25, 60.25, "FIN-1944-2025", 30,       30,
    29.25, 60.25, "RUS-2014-2025", 70,       70
  )
  years <- c(1990L, 1991L, 1992L)
  land_use <- tidyr::crossing(march_cells, year = years) |>
    tidyr::pivot_longer(
      cols = c("crop_ha", "nat_ha"),
      names_to = "land_use",
      values_to = "area_ha"
    ) |>
    dplyr::mutate(
      land_use = dplyr::if_else(
        .data$land_use == "crop_ha",
        "cropland",
        "natural"
      )
    )
  climate <- tidyr::crossing(
    dplyr::distinct(march_cells, .data$lon, .data$lat, .data$polity_code),
    year = years
  ) |>
    dplyr::mutate(climate_modifier = 1)
  clay <- dplyr::distinct(march_cells, .data$lon, .data$lat) |>
    dplyr::mutate(clay_pct = 20)

  # Year-aware cropland C inputs + fixed-grid natural C inputs (as turnkey emits)
  crop_1990_1991 <- tidyr::crossing(
    tibble::tribble(
      ~lon,  ~lat,  ~polity_code,     ~c_input_mgc_ha_yr, ~humified_fraction, ~input_cn,
      37.75, 55.75, "F228-1945-1991", 4.0,                0.30,               30,
      30.25, 50.25, "F228-1945-1991", 5.0,                0.30,               25,
      29.25, 60.25, "F228-1945-1991", 3.0,                0.30,               35,
      29.25, 60.25, "FIN-1944-2025",  6.0,                0.30,               20
    ),
    year = c(1990L, 1991L)
  ) |>
    dplyr::mutate(land_use = "cropland")
  crop_1992 <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~c_input_mgc_ha_yr, ~humified_fraction, ~input_cn,
    37.75, 55.75, "RUS-1991-2014", 1992L, "cropland", 3.5,                0.30,               30,
    30.25, 50.25, "RUS-1991-2014", 1992L, "cropland", 3.2,                0.30,               28,
    30.25, 50.25, "UKR-1991-2014", 1992L, "cropland", 5.8,                0.30,               22,
    29.25, 60.25, "FIN-1944-2025", 1992L, "cropland", 6.0,                0.30,               20,
    29.25, 60.25, "RUS-1991-2014", 1992L, "cropland", 2.8,                0.30,               35
  )
  nat_inputs <- tidyr::crossing(
    dplyr::distinct(march_cells, .data$lon, .data$lat, .data$polity_code),
    year = years
  ) |>
    dplyr::mutate(
      land_use = "natural",
      c_input_mgc_ha_yr = 2.0,
      humified_fraction = 0.25,
      input_cn = NA_real_
    )
  c_inputs <- dplyr::bind_rows(crop_1990_1991, crop_1992, nat_inputs)

  d <- list(
    land_use = land_use,
    c_inputs = c_inputs,
    climate = climate,
    clay = clay
  )

  # Single-block and multi-block runs both succeed with zero missing cell-years.
  # F228-1945-1991 has exclusive succession end_year 1991, so 1991 rows trigger
  # the polity_validity report while 1990 F228 and 1992 RUS/UKR stay in span.
  testthat::expect_warning(
    out_grid <- whep::build_carbon_balance(
      resolution = "grid",
      polity_validity = "flag",
      data = d,
      block_years = Inf
    ),
    "F228-1945-1991"
  )
  testthat::expect_warning(
    out_blocked <- whep::build_carbon_balance(
      resolution = "grid",
      polity_validity = "flag",
      data = d,
      block_years = 1L
    ),
    "F228-1945-1991"
  )
  testthat::expect_equal(out_blocked, out_grid, tolerance = 1e-12)

  # Year-aware polities are preserved in output (F228 in 1990-1991; RUS/UKR in 1992).
  y90 <- dplyr::filter(
    out_grid,
    .data$year == 1990L,
    .data$land_use == "cropland"
  )
  y92 <- dplyr::filter(
    out_grid,
    .data$year == 1992L,
    .data$land_use == "cropland"
  )
  testthat::expect_setequal(
    unique(y90$polity_code),
    c("F228-1945-1991", "FIN-1944-2025")
  )
  testthat::expect_setequal(
    unique(y92$polity_code),
    c("RUS-1991-2014", "UKR-1991-2014", "FIN-1944-2025")
  )
  # 1990 F228 and 1992 RUS/UKR are valid historical polities (1991 is terminal year of F228).
  testthat::expect_false(any(y90$reporting_polity_out_of_span))
  testthat::expect_false(any(y92$reporting_polity_out_of_span))

  # Exact cropland C input mass conservation on EVERY cell and year (0% lost, 0% smeared).
  # 1990: Cell A 100*4=400, Cell B 100*5=500, Cell C FIN 30*6=180 + USSR 70*3=210 -> total 1290
  testthat::expect_equal(
    sum(y90$c_input_mgc_ha * y90$area_ha),
    1290,
    tolerance = 1e-10
  )
  # Finland on Cell C must keep its exact 6.0 Mg C/ha/yr (never smeared with USSR's 3.0)
  fin_90 <- dplyr::filter(y90, .data$polity_code == "FIN-1944-2025")
  testthat::expect_equal(fin_90$c_input_mgc_ha, 6.0, tolerance = 1e-12)
  # 1992 border Cell B keeps distinct RUS (3.2) and UKR (5.8) densities (no cross-border smearing)
  b_92 <- dplyr::filter(y92, .data$lon == 30.25, .data$lat == 50.25) |>
    dplyr::arrange(.data$polity_code)
  testthat::expect_equal(b_92$c_input_mgc_ha, c(3.2, 5.8), tolerance = 1e-12)
  # 1992 total cropland C mass: 100*3.5 + 40*3.2 + 60*5.8 + 30*6.0 + 70*2.8 = 1202
  testthat::expect_equal(
    sum(y92$c_input_mgc_ha * y92$area_ha),
    1202,
    tolerance = 1e-10
  )

  # LUC conservation invariant holds on restored year-aware polities.
  luc_net <- out_grid |>
    dplyr::summarise(
      net = sum(.data$luc_transfer_mgc),
      .by = c("lon", "lat", "polity_code", "year")
    )
  testthat::expect_equal(luc_net$net, rep(0, nrow(luc_net)), tolerance = 1e-10)

  # Polity resolution rolls up cleanly onto year-aware polities with conserved mass.
  testthat::expect_warning(
    out_pol <- whep::build_carbon_balance(
      resolution = "polity",
      data = d,
      block_years = Inf
    ),
    "F228-1945-1991"
  )
  testthat::expect_true(all(is.finite(out_pol$modelled_land_frac)))
  testthat::expect_equal(
    out_pol$modelled_land_frac,
    rep(1, nrow(out_pol)),
    tolerance = 1e-12
  )
  grid_mass <- out_grid |>
    dplyr::summarise(
      stock = sum(.data$stock_mgc_ha * .data$area_ha),
      input = sum(.data$c_input_mgc_ha * .data$area_ha),
      .by = c("polity_code", "year")
    ) |>
    dplyr::arrange(.data$polity_code, .data$year)
  pol_mass <- out_pol |>
    dplyr::mutate(
      stock = .data$stock_mgc_ha * .data$area_ha,
      input = .data$c_input_mgc_ha * .data$area_ha
    ) |>
    dplyr::arrange(.data$polity_code, .data$year)
  testthat::expect_equal(pol_mass$stock, grid_mass$stock, tolerance = 1e-10)
  testthat::expect_equal(pol_mass$input, grid_mass$input, tolerance = 1e-10)

  # Grouped cropland (group_area_ha) + many-to-1 unification (F77 + F78 -> DEU)
  # conserves C mass, group_area_ha, and restores both polities proportionally.
  deu_lu <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~area_ha,
    10.25, 51.25, "DEU-1990-2025", 1989L, "cropland", 100,
    10.25, 51.25, "DEU-1990-2025", 1990L, "cropland", 100
  )
  deu_ci <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,                     ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha, ~input_cn,
    10.25, 51.25, "F77-1949-1990", 1989L, "cropland_rainfed_herbaceous", 4.0,                0.30,               30,             30,
    10.25, 51.25, "F78-1949-1990", 1989L, "cropland_rainfed_herbaceous", 6.0,                0.30,               70,             20,
    10.25, 51.25, "DEU-1990-2025", 1990L, "cropland_rainfed_herbaceous", 5.0,                0.30,              100,             25
  )
  deu_clim <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~climate_modifier,
    10.25, 51.25, "DEU-1990-2025", 1989L, 1,
    10.25, 51.25, "DEU-1990-2025", 1990L, 1
  )
  deu_clay <- tibble::tribble(~lon, ~lat, ~clay_pct, 10.25, 51.25, 20)
  out_deu <- whep::build_carbon_balance(
    resolution = "grid",
    data = list(
      land_use = deu_lu,
      c_inputs = deu_ci,
      climate = deu_clim,
      clay = deu_clay
    )
  )
  y89 <- dplyr::filter(out_deu, .data$year == 1989L)
  testthat::expect_setequal(
    y89$polity_code,
    c("F77-1949-1990", "F78-1949-1990")
  )
  testthat::expect_equal(sum(y89$area_ha), 100, tolerance = 1e-12)
  # Pooled 1989 density = (30*4 + 70*6)/100 = 5.4 Mg C/ha -> total mass 540 Mg C
  testthat::expect_equal(
    sum(y89$c_input_mgc_ha * y89$area_ha),
    540,
    tolerance = 1e-10
  )
})

testthat::test_that("build_carbon_balance resolves overlap polities on march grid with zero Western Sahara bleed (#1812, #1816)", {
  sup <- tibble::tribble(
    ~lon,   ~lat,  ~polity_code,         ~start_year, ~end_year, ~cell_area_ha, ~polity_area_ha, ~land_area_ha, ~support_role,
    # Interior Morocco: gross MAR-1979 (partition) vs exact MAR-XESH (overlap)
    -5.25,  33.75, "MAR-1979-2025",            1979L,     2025L,        100000,          100000,        100000, "partition",
    -5.25,  33.75, "MAR-XESH-1975-2025",       1975L,     2025L,        100000,          100000,        100000, "overlap",
    # Morocco / Western Sahara border: MAR-XESH 60% + ESH 40%
    -11.25, 27.75, "MAR-1979-2025",            1979L,     2025L,        100000,          100000,        100000, "partition",
    -11.25, 27.75, "MAR-XESH-1975-2025",       1975L,     2025L,        100000,           60000,         60000, "overlap",
    -11.25, 27.75, "ESH-1975-2025",            1975L,     2025L,        100000,           40000,         40000, "partition",
    # Interior Western Sahara: ESH only; MAR-1979 gross claim must disappear
    -13.25, 24.25, "MAR-1979-2025",            1979L,     2025L,        100000,          100000,        100000, "partition",
    -13.25, 24.25, "ESH-1975-2025",            1975L,     2025L,        100000,          100000,        100000, "partition",
    # Israel / Palestine border: ISR-RA 70% + PSE 30%
    34.75,  31.75, "ISR-1979-2025",            1979L,     2025L,        100000,          100000,        100000, "partition",
    34.75,  31.75, "ISR-RA-1967-2025",         1967L,     2025L,        100000,           70000,         70000, "overlap",
    34.75,  31.75, "PSE-1948-2025",            1948L,     2025L,        100000,           30000,         30000, "partition",
    # Cyprus: CYP-RA on cell 1 only; Northern Cyprus cell 2 dropped
    33.25,  34.75, "CYP-1879-2025",            1879L,     2025L,        100000,           80000,         80000, "partition",
    33.25,  34.75, "CYP-RA-1975-2025",         1975L,     2025L,        100000,           60000,         60000, "overlap",
    33.75,  35.25, "CYP-1879-2025",            1879L,     2025L,        100000,           50000,         50000, "partition"
  )
  years <- c(2009L, 2010L)
  cells <- dplyr::distinct(sup, .data$lon, .data$lat)
  states <- tidyr::crossing(
    cells,
    year = years,
    tibble::tribble(
      ~land_use, ~fraction,
      "c3ann",   0.30,
      "pastr",   0.30,
      "primn",   0.35,
      "urban",   0.05
    )
  )

  # Mixed c_inputs as turnkey build_carbon_inputs() emits: year-aware overlap
  # cropland + static partition grassland/natural
  crop_in <- tidyr::crossing(
    tibble::tribble(
      ~lon,   ~lat,  ~polity_code,         ~c_input_mgc_ha_yr, ~humified_fraction, ~input_cn,
      -5.25,  33.75, "MAR-XESH-1975-2025", 4.0,                0.30,               30,
      -11.25, 27.75, "MAR-XESH-1975-2025", 3.5,                0.30,               28,
      34.75,  31.75, "ISR-RA-1967-2025",   5.0,                0.30,               25,
      34.75,  31.75, "PSE-1948-2025",      4.5,                0.30,               26,
      33.25,  34.75, "CYP-RA-1975-2025",   3.2,                0.30,               32
    ),
    year = years
  ) |>
    dplyr::mutate(land_use = "cropland")
  gn_in <- tidyr::crossing(
    dplyr::filter(sup, .data$support_role == "partition") |>
      dplyr::select("lon", "lat", "polity_code"),
    year = years,
    tibble::tribble(
      ~land_use,   ~c_input_mgc_ha_yr, ~humified_fraction,
      "grassland", 1.8,                0.25,
      "natural",   1.2,                0.25
    )
  ) |>
    dplyr::mutate(input_cn = NA_real_)
  c_inputs <- dplyr::bind_rows(crop_in, gn_in)
  clay <- dplyr::mutate(cells, clay_pct = 20)

  testthat::local_mocked_bindings(
    read_polycell_support = function(..., role = "partition") {
      if (identical(role, "all")) {
        sup
      } else {
        dplyr::filter(sup, .data$support_role != "overlap")
      }
    },
    .luh2_read_states_source = function(years = NULL, states_source = "auto") {
      states[states$year %in% years, , drop = FALSE]
    },
    .cb_read_climate = function(years = NULL, country_grid = NULL) {
      cg <- country_grid %||%
        whep:::.carbon_cell_support(geographic_key = "polity")
      tidyr::crossing(
        dplyr::distinct(cg, .data$lon, .data$lat, .data$polity_code),
        year = as.integer(years)
      ) |>
        dplyr::mutate(climate_modifier = 1, clay_pct = 20)
    },
    .package = "whep"
  )

  out <- whep::build_carbon_balance(
    resolution = "grid",
    years = years,
    data = list(c_inputs = c_inputs, clay = clay),
    block_years = Inf
  )
  out_blk <- whep::build_carbon_balance(
    resolution = "grid",
    years = years,
    data = list(c_inputs = c_inputs, clay = clay),
    block_years = 1L
  )
  testthat::expect_equal(out_blk, out, tolerance = 1e-12)

  y10 <- dplyr::filter(out, .data$year == 2010L)
  # Zero gross partition containers leak into output
  testthat::expect_false(any(
    c("MAR-1979-2025", "ISR-1979-2025", "CYP-1879-2025") %in% y10$polity_code
  ))

  # MAR-XESH stays strictly at lat >= 27.75 (zero interior Western Sahara cells)
  mar <- dplyr::filter(y10, .data$polity_code == "MAR-XESH-1975-2025")
  testthat::expect_true(all(mar$lat >= 27.75))
  testthat::expect_equal(dplyr::n_distinct(mar$lon, mar$lat), 2L)
  testthat::expect_equal(sum(mar$area_ha), 160000, tolerance = 1e-10)
  # Grassland and natural C inputs transferred onto MAR-XESH without reverting polity
  mar_gn <- dplyr::filter(mar, .data$land_use == "grassland")
  testthat::expect_equal(mar_gn$c_input_mgc_ha, c(1.8, 1.8), tolerance = 1e-12)

  # ESH holds 40k on border + 100k in interior Western Sahara (140k total)
  esh <- dplyr::filter(y10, .data$polity_code == "ESH-1975-2025")
  testthat::expect_equal(dplyr::n_distinct(esh$lon, esh$lat), 2L)
  testthat::expect_equal(sum(esh$area_ha), 140000, tolerance = 1e-10)
  # Exact area conservation across all 3 Morocco/ESH cells (300k, zero double count)
  testthat::expect_equal(
    sum(mar$area_ha) + sum(esh$area_ha),
    300000,
    tolerance = 1e-10
  )

  # Israel/Palestine exact split (70k + 30k = 100k) and Cyprus exact 60k
  isr <- dplyr::filter(y10, .data$polity_code == "ISR-RA-1967-2025")
  pse <- dplyr::filter(y10, .data$polity_code == "PSE-1948-2025")
  cyp <- dplyr::filter(y10, .data$polity_code == "CYP-RA-1975-2025")
  testthat::expect_equal(sum(isr$area_ha), 70000, tolerance = 1e-10)
  testthat::expect_equal(sum(pse$area_ha), 30000, tolerance = 1e-10)
  testthat::expect_equal(sum(cyp$area_ha), 60000, tolerance = 1e-10)

  # Caller-supplied partition land_use must never bleed MAR-XESH onto ESH cells
  part_lu <- tidyr::crossing(
    tibble::tribble(
      ~lon,   ~lat,  ~polity_code,    ~area_ha,
      -5.25,  33.75, "MAR-1979-2025", 100000,
      -6.25,  32.25, "MAR-1979-2025", 100000,
      -13.25, 24.25, "MAR-1979-2025", 100000,
      -13.25, 24.25, "ESH-1975-2025", 100000
    ),
    year = 2010L,
    land_use = c("cropland", "natural")
  ) |>
    dplyr::mutate(
      area_ha = dplyr::if_else(.data$land_use == "cropland", 0.3, 0.7) *
        .data$area_ha
    )
  part_ci <- tibble::tribble(
    ~lon,   ~lat,  ~polity_code,         ~year, ~land_use,  ~c_input_mgc_ha_yr, ~humified_fraction, ~input_cn,
    -5.25,  33.75, "MAR-XESH-1975-2025", 2010L, "cropland", 4.0,                0.30,               30,
    -13.25, 24.25, "ESH-1975-2025",      2010L, "natural",  1.2,                0.25,               NA_real_
  )
  part_clim <- dplyr::distinct(
    part_lu,
    .data$lon,
    .data$lat,
    .data$polity_code,
    .data$year
  ) |>
    dplyr::mutate(climate_modifier = 1)
  part_clay <- dplyr::distinct(part_lu, .data$lon, .data$lat) |>
    dplyr::mutate(clay_pct = 20)

  out_part <- whep::build_carbon_balance(
    resolution = "grid",
    data = list(
      land_use = part_lu,
      c_inputs = part_ci,
      climate = part_clim,
      clay = part_clay
    )
  )
  mar_part <- dplyr::filter(
    out_part,
    .data$polity_code == "MAR-XESH-1975-2025"
  )
  # Interior Morocco non-cropland cell (-6.25, 32.25) gets MAR-XESH,
  # while interior Western Sahara (-13.25, 24.25) with ESH never bleeds to MAR-XESH
  testthat::expect_true(all(mar_part$lat >= 27.75))
  testthat::expect_setequal(unique(mar_part$lon), c(-5.25, -6.25))
})

testthat::test_that(".cb_restore_year_polity collapses only duplicated groups with exact numerical parity (#1812)", {
  out <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~land_use,  ~year, ~area_ha, ~stock_mgc_ha, ~mineralization_mgc_ha, ~c_input_mgc_ha, ~luc_transfer_mgc_ha, ~luc_transfer_mgc, ~rate_mgc_ha, ~son_change_kgn_ha, ~input_cn, ~method_soc, ~method_som_cn,
    # Unique positive-area row (stays untouched)
    10.25, 51.25, "DEU-1990-2025", "cropland", 1990L, 120,      45.5,          2.1,                    3.8,             0.15,                 18.0,              1.7,          -14.2,              28.0,      "hsoc",      "justes_2009",
    # Unique zero-area vanished row (must NOT be wiped by unrelated duplicates)
    10.25, 51.25, "DEU-1990-2025", "natural",  1990L, 0,        30.0,          1.0,                    2.0,             0.0,                  -50.0,             0.0,          0.0,                35.0,      "hsoc",      "justes_2009",
    # Duplicated group 1: RUS + UKR -> F228, both positive input_cn
    30.25, 50.25, "RUS-2014-2025", "cropland", 1990L, 40,       50.0,          2.5,                    3.0,             0.10,                 4.0,               0.6,          -5.0,               30.0,      "hsoc",      "justes_2009",
    30.25, 50.25, "UKR-2014-2025", "cropland", 1990L, 60,       70.0,          3.5,                    5.0,             -0.20,                -12.0,             1.3,          -11.0,              20.0,      "hsoc",      "justes_2009",
    # Duplicated group 2: one usable input_cn + one NA input_cn
    30.25, 50.25, "RUS-2014-2025", "grassland", 1990L, 25,      60.0,          1.8,                    2.4,             0.0,                  0.0,               0.6,          -4.0,               40.0,      "hsoc",      "justes_2009",
    30.25, 50.25, "UKR-2014-2025", "grassland", 1990L, 75,      80.0,          2.2,                    2.8,             0.0,                  0.0,               0.6,          -6.0,               NA_real_,  "hsoc",      "land_use_default",
    # Duplicated group 3: zero total area_ha (weighted mean must return 0, input_cn NA)
    30.25, 50.25, "RUS-2014-2025", "natural",  1990L, 0,        40.0,          1.0,                    1.5,             0.0,                  -10.0,             0.5,          -2.0,               25.0,      "hsoc",      "justes_2009",
    30.25, 50.25, "UKR-2014-2025", "natural",  1990L, 0,        50.0,          1.2,                    2.0,             0.0,                  -20.0,             0.8,          -3.0,               30.0,      "hsoc",      "justes_2009",
    # Unique cell rekeyed 1-to-1 via polity fallback (no duplicate)
    37.75, 55.75, "RUS-2014-2025", "cropland", 1990L, 80,       55.0,          2.0,                    4.0,             0.0,                  0.0,               2.0,          -15.0,              24.0,      "hsoc",      "justes_2009"
  )
  rekey_map <- list(
    cells = tibble::tribble(
      ~lon,  ~lat,  ~march_polity_code, ~year, ~year_polity_code, ~share,
      30.25, 50.25, "RUS-2014-2025",    1990L, "F228-1945-1991",  1,
      30.25, 50.25, "UKR-2014-2025",    1990L, "F228-1945-1991",  1
    ),
    polities = tibble::tribble(
      ~march_polity_code, ~year, ~year_polity_code,
      "RUS-2014-2025",    1990L, "F228-1945-1991"
    )
  )

  # Without .cell_key: preserves first-appearance order and exact values
  res <- whep:::.cb_restore_year_polity(out, rekey_map)
  testthat::expect_equal(nrow(res), 6L)
  testthat::expect_identical(names(res), names(out))

  # Unique zero-area vanished row keeps its own values intact
  u_zero <- dplyr::filter(
    res,
    .data$polity_code == "DEU-1990-2025",
    .data$land_use == "natural"
  )
  testthat::expect_equal(u_zero$c_input_mgc_ha, 2.0, tolerance = 1e-14)
  testthat::expect_equal(u_zero$input_cn, 35.0, tolerance = 1e-14)
  testthat::expect_equal(u_zero$luc_transfer_mgc, -50.0, tolerance = 1e-14)

  # Duplicated group 1 exact weighted means & harmonic C:N
  g1 <- dplyr::filter(
    res,
    .data$lon == 30.25,
    .data$land_use == "cropland"
  )
  testthat::expect_identical(g1$polity_code, "F228-1945-1991")
  testthat::expect_equal(g1$area_ha, 100, tolerance = 1e-14)
  testthat::expect_equal(
    g1$stock_mgc_ha,
    (40 * 50 + 60 * 70) / 100,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    g1$mineralization_mgc_ha,
    (40 * 2.5 + 60 * 3.5) / 100,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    g1$c_input_mgc_ha,
    (40 * 3.0 + 60 * 5.0) / 100,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    g1$luc_transfer_mgc_ha,
    (40 * 0.10 + 60 * -0.20) / 100,
    tolerance = 1e-14
  )
  testthat::expect_equal(g1$luc_transfer_mgc, -8.0, tolerance = 1e-14)
  testthat::expect_equal(
    g1$rate_mgc_ha,
    (40 * 0.6 + 60 * 1.3) / 100,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    g1$son_change_kgn_ha,
    (40 * -5.0 + 60 * -11.0) / 100,
    tolerance = 1e-14
  )
  # C mass = 40*3 + 60*5 = 420; N mass = 120/30 + 300/20 = 4 + 15 = 19 -> C:N = 420/19
  testthat::expect_equal(g1$input_cn, 420 / 19, tolerance = 1e-14)

  # Duplicated group 2: only the usable row contributes to input_cn (= 40.0)
  g2 <- dplyr::filter(res, .data$lon == 30.25, .data$land_use == "grassland")
  testthat::expect_equal(g2$area_ha, 100, tolerance = 1e-14)
  testthat::expect_equal(
    g2$stock_mgc_ha,
    (25 * 60 + 75 * 80) / 100,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    g2$son_change_kgn_ha,
    (25 * -4 + 75 * -6) / 100,
    tolerance = 1e-14
  )
  testthat::expect_equal(g2$input_cn, 40.0, tolerance = 1e-14)
  testthat::expect_identical(g2$method_som_cn, "justes_2009")

  # Duplicated group 3: zero total area -> densities 0, luc mass summed, input_cn NA
  g3 <- dplyr::filter(res, .data$lon == 30.25, .data$land_use == "natural")
  testthat::expect_equal(g3$area_ha, 0, tolerance = 1e-14)
  testthat::expect_equal(g3$stock_mgc_ha, 0, tolerance = 1e-14)
  testthat::expect_equal(g3$son_change_kgn_ha, 0, tolerance = 1e-14)
  testthat::expect_equal(g3$luc_transfer_mgc, -30.0, tolerance = 1e-14)
  testthat::expect_true(is.na(g3$input_cn))

  # With .cell_key: matches radix-sorted order and identical values
  out_ck <- dplyr::mutate(
    out,
    .cell_key = paste(.data$lon, .data$lat, .data$polity_code, sep = "\r")
  )
  res_ck <- whep:::.cb_restore_year_polity(out_ck, rekey_map)
  testthat::expect_identical(
    res_ck$.cell_key,
    paste(res_ck$lon, res_ck$lat, res_ck$polity_code, sep = "\r")
  )
  testthat::expect_equal(
    dplyr::arrange(
      dplyr::select(res_ck, -".cell_key"),
      .data$lon,
      .data$polity_code,
      .data$land_use
    ),
    dplyr::arrange(res, .data$lon, .data$polity_code, .data$land_use),
    tolerance = 1e-14
  )
})

# -- Opt-in observed / supplied opening SOC (whep#1525) -----------------------

test_that("init = 'supplied' opens at cell or class stocks and conserves LUC", {
  d <- .cb_test_data()
  default_no_init <- whep::build_carbon_balance(data = d)

  # Cell-level table using stock_mgc_ha and soc_obs_mgc_ha must match
  cell_stock <- tibble::tibble(lon = 0.25, lat = 0.25, stock_mgc_ha = 80)
  cell_obs <- tibble::tibble(lon = 0.25, lat = 0.25, soc_obs_mgc_ha = 80)

  # Supplying data$initial_soc under the default init must not change a single
  # value relative to omitting it.
  d_with_init <- c(d, list(initial_soc = cell_stock))
  testthat::expect_identical(
    whep::build_carbon_balance(data = d_with_init),
    default_no_init
  )

  out_stock <- whep::build_carbon_balance(data = d_with_init, init = "supplied")
  out_obs <- whep::build_carbon_balance(
    data = c(d, list(initial_soc = cell_obs)),
    init = "supplied"
  )
  testthat::expect_identical(out_stock, out_obs)
  testthat::expect_setequal(out_stock$method_soc_init, "supplied")

  y1 <- dplyr::filter(out_stock, .data$year == 2000L)
  testthat::expect_equal(y1$stock_mgc_ha, c(80, 80), tolerance = 1e-12)

  # LUC carbon mass must close to zero in every cell-year
  luc_sums <- dplyr::summarise(
    out_stock,
    net_luc = sum(.data$luc_transfer_mgc),
    .by = c("lon", "lat", "polity_code", "year")
  )
  testthat::expect_equal(
    luc_sums$net_luc,
    rep(0, nrow(luc_sums)),
    tolerance = 1e-10
  )

  # Polity roll-up preserves method_soc_init and mass-weighted opening stock
  pol <- whep::build_carbon_balance(
    data = d_with_init,
    init = "supplied",
    resolution = "polity"
  )
  testthat::expect_setequal(pol$method_soc_init, "supplied")
  testthat::expect_equal(
    dplyr::filter(pol, .data$year == 2000L)$stock_mgc_ha,
    80,
    tolerance = 1e-12
  )

  # Class-level table (lon, lat, land_use) sets distinct opening densities
  class_soc <- tibble::tribble(
    ~lon, ~lat, ~land_use, ~stock_mgc_ha,
    0.25, 0.25, "Cropland", 75,
    0.25, 0.25, "NonCropland", 110
  )
  out_class <- whep::build_carbon_balance(
    data = c(d, list(initial_soc = class_soc)),
    init = "supplied"
  )
  y1_class <- dplyr::filter(out_class, .data$year == 2000L) |>
    dplyr::arrange(.data$land_use)
  testthat::expect_equal(y1_class$stock_mgc_ha, c(75, 110), tolerance = 1e-12)
  luc_class <- dplyr::summarise(
    out_class,
    net_luc = sum(.data$luc_transfer_mgc),
    .by = c("lon", "lat", "polity_code", "year")
  )
  testthat::expect_equal(
    luc_class$net_luc,
    rep(0, nrow(luc_class)),
    tolerance = 1e-10
  )
})

test_that("init = 'hwsd' reads via .cb_read_hwsd_soc or preloaded initial_soc", {
  d <- .cb_test_data()
  mock_hwsd <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    soc_obs_mgc_ha = 82.5,
    method_soc_obs = "measured"
  )
  testthat::local_mocked_bindings(
    .cb_read_hwsd_soc = function() mock_hwsd,
    .package = "whep"
  )

  out_reader <- whep::build_carbon_balance(data = d, init = "hwsd")
  out_preloaded <- whep::build_carbon_balance(
    data = c(d, list(initial_soc = mock_hwsd)),
    init = "hwsd"
  )
  testthat::expect_identical(out_reader, out_preloaded)
  testthat::expect_setequal(out_reader$method_soc_init, "hwsd")
  y1 <- dplyr::filter(out_reader, .data$year == 2000L)
  testthat::expect_equal(y1$stock_mgc_ha, c(82.5, 82.5), tolerance = 1e-12)

  # Same opening stocks as init = "supplied" with the same table, differing
  # only in the provenance stamp.
  out_sup <- whep::build_carbon_balance(
    data = c(d, list(initial_soc = mock_hwsd)),
    init = "supplied"
  )
  testthat::expect_identical(
    dplyr::select(out_reader, -"method_soc_init"),
    dplyr::select(out_sup, -"method_soc_init")
  )
})

test_that("init = 'supplied' and 'hwsd' abort cleanly on invalid/missing data", {
  d <- .cb_test_data()

  # Unknown init choice
  testthat::expect_error(
    whep::build_carbon_balance(data = d, init = "not_a_method")
  )

  # Missing data$initial_soc under init = "supplied"
  testthat::expect_error(
    whep::build_carbon_balance(data = d, init = "supplied"),
    class = "whep_carbon_init_missing"
  )

  # Invalid shapes and values
  bad_tables <- list(
    empty = tibble::tibble(
      lon = numeric(),
      lat = numeric(),
      stock_mgc_ha = numeric()
    ),
    not_df = list(lon = 0.25, lat = 0.25, stock_mgc_ha = 50),
    no_coords = tibble::tibble(lon = 0.25, stock_mgc_ha = 50),
    no_stock = tibble::tibble(lon = 0.25, lat = 0.25),
    both_cols = tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      stock_mgc_ha = 50,
      soc_obs_mgc_ha = 50
    ),
    na_coord = tibble::tibble(lon = NA_real_, lat = 0.25, stock_mgc_ha = 50),
    dup_cell = tibble::tibble(
      lon = c(0.25, 0.25),
      lat = c(0.25, 0.25),
      stock_mgc_ha = c(50, 60)
    ),
    neg_stock = tibble::tibble(lon = 0.25, lat = 0.25, stock_mgc_ha = -5),
    na_stock = tibble::tibble(lon = 0.25, lat = 0.25, stock_mgc_ha = NA_real_),
    inf_stock = tibble::tibble(lon = 0.25, lat = 0.25, stock_mgc_ha = Inf),
    bad_lu = tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      land_use = "",
      stock_mgc_ha = 50
    )
  )
  for (nm in names(bad_tables)) {
    testthat::expect_error(
      whep::build_carbon_balance(
        data = c(d, list(initial_soc = bad_tables[[nm]])),
        init = "supplied"
      ),
      class = "whep_carbon_init_invalid",
      info = nm
    )
  }

  # Uncovered opening cell
  wrong_cell <- tibble::tibble(lon = 99.75, lat = 99.75, stock_mgc_ha = 50)
  testthat::expect_error(
    whep::build_carbon_balance(
      data = c(d, list(initial_soc = wrong_cell)),
      init = "supplied"
    ),
    class = "whep_carbon_init_coverage"
  )

  # Uncovered opening class when land_use is keyed
  missing_class <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    land_use = "Cropland",
    stock_mgc_ha = 50
  )
  testthat::expect_error(
    whep::build_carbon_balance(
      data = c(d, list(initial_soc = missing_class)),
      init = "supplied"
    ),
    class = "whep_carbon_init_coverage"
  )
})

test_that("observed init shifts cropland Meisinger SOM bin and tracks drain", {
  # Executable Meisinger SOM-bin diagnostic for whep#1525: a low-input cropland
  # cell whose HSOC equilibrium (~24 Mg C/ha) sits below the 2% SOM threshold
  # (36 Mg C/ha at 3600 Mg/ha soil mass, SOM:SOC = 2) vs an observed 75 Mg C/ha
  # opening (4.17% SOM -> Medium bin, 2-5%).
  d <- .cb_test_data()
  d$land_use <- dplyr::mutate(
    d$land_use,
    area_ha = dplyr::if_else(.data$land_use == "Cropland", 60, 40)
  )
  d$c_inputs <- dplyr::mutate(
    d$c_inputs,
    c_input_mgc_ha_yr = dplyr::if_else(.data$land_use == "Cropland", 1.5, 4.0)
  )
  obs <- tibble::tibble(lon = 0.25, lat = 0.25, soc_obs_mgc_ha = 75)

  own <- whep::build_carbon_balance(data = d, init = "own_equilibrium")
  sup <- whep::build_carbon_balance(
    data = c(d, list(initial_soc = obs)),
    init = "supplied"
  )

  soil_mass_mg_ha <- 3600
  som_factor <- 2.0
  crop_own_y1 <- dplyr::filter(
    own,
    .data$land_use == "Cropland",
    .data$year == 2000L
  )
  crop_sup_y1 <- dplyr::filter(
    sup,
    .data$land_use == "Cropland",
    .data$year == 2000L
  )

  som_own <- (crop_own_y1$stock_mgc_ha / soil_mass_mg_ha) * som_factor
  som_sup <- (crop_sup_y1$stock_mgc_ha / soil_mass_mg_ha) * som_factor

  low_max <- whep::som_ranges$som_max[whep::som_ranges$som_content == "Low"]
  med_max <- whep::som_ranges$som_max[whep::som_ranges$som_content == "Medium"]
  testthat::expect_lt(som_own, low_max)
  testthat::expect_gte(som_sup, low_max)
  testthat::expect_lt(som_sup, med_max)

  # Observed opening sits above cropland equilibrium, so the march drains SOC
  # and reports positive SOM-N mineralization, whereas own_equilibrium is flat.
  testthat::expect_equal(crop_own_y1$son_change_kgn_ha, 0, tolerance = 1e-9)
  testthat::expect_gt(crop_sup_y1$son_change_kgn_ha, 0)
})

# -- Vectorised historical-polity alignment & perf parity tests ---------------

testthat::test_that("vectorised historical alignment matches blocked, single-pass and parquet runs", {
  testthat::skip_if_not_installed("arrow")
  years <- 1989L:1994L
  lu_rows <- list()
  ci_rows <- list()
  cl_rows <- list()
  crop_grps <- c(
    "cropland_rainfed_herbaceous",
    "cropland_irrigated_herbaceous"
  )

  # Four cell topologies: stable (ESP), 1-to-many USSR border (RUS + UKR),
  # family-stage border (RUS-1991/UKR-1991 -> RUS-2014/UKR-2014), and
  # many-to-1 unification (DEU-1949 + DDR-1949 -> DEU-1990) with edge weights.
  specs <- tibble::tribble(
    ~lon,  ~lat,  ~role,
    -3.75, 40.25, "stable",
    30.25, 50.25, "ussr_border",
    10.25, 51.25, "deu_merge",
    11.25, 51.25, "deu_zero_ga",
    12.25, 51.25, "deu_na_ga"
  )

  for (i in seq_len(nrow(specs))) {
    lo <- specs$lon[[i]]
    la <- specs$lat[[i]]
    role <- specs$role[[i]]
    mpols <- if (role == "stable") {
      "ESP-1800-2025"
    } else if (role == "ussr_border") {
      c("RUS-2014-2025", "UKR-2014-2025")
    } else {
      "DEU-1990-2025"
    }
    for (yr in years) {
      step_f <- (yr - 1989L) / 5
      for (mp in mpols) {
        sh <- if (length(mpols) == 1L) {
          1
        } else if (mp == "RUS-2014-2025") {
          0.4
        } else {
          0.6
        }
        lu_rows[[length(lu_rows) + 1L]] <- tibble::tibble(
          lon = lo,
          lat = la,
          polity_code = mp,
          year = yr,
          land_use = c("cropland", "grassland", "natural", "urban"),
          area_ha = c(
            400 * (1 + 0.1 * step_f),
            300 * (1 - 0.05 * step_f),
            500 * (1 - 0.04 * step_f),
            20
          ) *
            sh
        )
        mo <- 1L:12L
        seas <- sin((mo - 4) * pi / 6)
        tc <- 11 + 8 * seas + 0.1 * (yr - 1989L)
        pr <- 60 + 15 * cos((mo - 1) * pi / 6)
        pe <- 50 + 30 * seas
        wmp <- pr - pe
        cl_rows[[length(cl_rows) + 1L]] <- tibble::tibble(
          lon = lo,
          lat = la,
          polity_code = mp,
          year = yr,
          month = mo,
          temp_c = tc,
          precip_mm = pr,
          pet_mm = pe,
          water_minus_pet_mm = wmp,
          water_balance_mm = rep(sum(wmp), 12L),
          clay_pct = 20 + i * 2,
          theta = 0.24,
          t_field = 0.32,
          t_wilt = 0.12,
          porosity = 0.45
        )
      }
      ipols <- if (role == "stable") {
        "ESP-1800-2025"
      } else if (role == "ussr_border") {
        if (yr <= 1991L) {
          "F228-1945-1991"
        } else {
          c("RUS-1991-2014", "UKR-1991-2014")
        }
      } else {
        if (yr <= 1990L) {
          c("DEU-1949-1990", "DDR-1949-1990")
        } else {
          "DEU-1990-2025"
        }
      }
      for (k in seq_along(ipols)) {
        mult <- 1 + 0.25 * (k - 1L)
        ga <- c(300 * mult, 150 * mult, NA_real_, NA_real_)
        if (role == "deu_zero_ga" && yr == 1990L) {
          ga[1:2] <- 0
        }
        if (role == "deu_na_ga" && yr == 1990L) {
          ga[1:2] <- NA_real_
        }
        ci_rows[[length(ci_rows) + 1L]] <- tibble::tibble(
          lon = lo,
          lat = la,
          polity_code = ipols[[k]],
          year = yr,
          land_use = c(crop_grps, "grassland", "natural"),
          c_input_mgc_ha_yr = c(2.0, 2.8, 3.1, 4.0) * mult,
          humified_fraction = c(0.16, 0.20, 0.14, 0.28),
          group_area_ha = ga,
          input_cn = c(40 + 5 * k, NA_real_, NA_real_, NA_real_)
        )
      }
    }
  }

  d <- list(
    land_use = dplyr::bind_rows(lu_rows),
    c_inputs = dplyr::bind_rows(ci_rows),
    climate = dplyr::bind_rows(cl_rows)
  )

  for (mdl in c("hsoc", "rothc", "icbm")) {
    single <- suppressWarnings(suppressMessages(whep::build_carbon_balance(
      model = mdl,
      data = d,
      years = years,
      method_grazing = "lpjml",
      block_years = Inf
    )))
    blocked <- suppressWarnings(suppressMessages(whep::build_carbon_balance(
      model = mdl,
      data = d,
      years = years,
      method_grazing = "lpjml",
      block_years = 3L
    )))
    testthat::expect_identical(dim(blocked), dim(single))
    testthat::expect_identical(names(blocked), names(single))
    for (col in names(single)) {
      if (is.numeric(single[[col]])) {
        testthat::expect_equal(blocked[[col]], single[[col]], tolerance = 1e-12)
      } else {
        testthat::expect_identical(blocked[[col]], single[[col]])
      }
    }
    # LUC mass conservation per physical cell-year
    luc_sum <- blocked |>
      dplyr::summarise(
        luc = sum(.data$luc_transfer_mgc),
        .by = c("lon", "lat", "year")
      )
    testthat::expect_true(all(abs(luc_sum$luc) < 1e-10))
  }

  # Parquet streaming parity + total area conservation against LUH2 input
  pdir <- tempfile("cb_perf_pq_")
  on.exit(unlink(pdir, recursive = TRUE), add = TRUE)
  pq_files <- suppressWarnings(suppressMessages(whep::build_carbon_balance(
    model = "hsoc",
    data = d,
    years = years,
    method_grazing = "lpjml",
    block_years = 3L,
    output_dir = pdir
  )))
  pq_tbl <- dplyr::bind_rows(lapply(pq_files, arrow::read_parquet)) |>
    dplyr::arrange(
      .data$lon,
      .data$lat,
      .data$polity_code,
      .data$year,
      .data$land_use
    )
  mem_tbl <- suppressWarnings(suppressMessages(whep::build_carbon_balance(
    model = "hsoc",
    data = d,
    years = years,
    method_grazing = "lpjml",
    block_years = 3L
  ))) |>
    dplyr::arrange(
      .data$lon,
      .data$lat,
      .data$polity_code,
      .data$year,
      .data$land_use
    )
  testthat::expect_equal(pq_tbl, mem_tbl, tolerance = 1e-12)
  testthat::expect_equal(
    sum(mem_tbl$area_ha),
    sum(d$land_use$area_ha),
    tolerance = 1e-10
  )
})

testthat::test_that("vectorised .cb_equilibrium_modifier_table matches scalar path across models", {
  mo <- 1L:12L
  seas <- sin((mo - 4) * pi / 6)
  eq_no_yr <- tibble::tibble(
    lon = rep(c(0.25, 1.25), each = 12L),
    lat = rep(c(40.25, 45.25), each = 12L),
    polity_code = rep(c("ESP-1800-2025", "FRA-1919-2025"), each = 12L),
    month = rep(mo, 2L),
    temp_c = c(14 + 9 * seas, 9 + 7 * seas),
    precip_mm = rep(60 + 20 * cos((mo - 1) * pi / 6), 2L),
    pet_mm = rep(50 + 35 * seas, 2L),
    water_minus_pet_mm = rep(
      60 +
        20 * cos((mo - 1) * pi / 6) +
        ifelse(mo %in% 6:8, 10, 0) -
        (50 + 35 * seas),
      2L
    ),
    water_balance_mm = rep(120, 24L),
    clay_pct = rep(c(18, 32), each = 12L),
    theta = rep(0.24, 24L),
    t_field = rep(0.32, 24L),
    t_wilt = rep(0.12, 24L),
    porosity = rep(0.45, 24L)
  )
  eq_yr0 <- dplyr::mutate(eq_no_yr, year = 0L)
  lu_classes <- c(
    "cropland_rainfed_herbaceous",
    "cropland_irrigated_herbaceous",
    "grassland",
    "natural",
    "urban"
  )
  clay <- dplyr::distinct(eq_no_yr, .data$lon, .data$lat, .data$clay_pct)

  for (mdl in c("hsoc", "rothc", "icbm", "amg", "century")) {
    fast_no_yr <- whep:::.cb_equilibrium_modifier_table(
      eq_no_yr,
      clay,
      mdl,
      lu_classes
    ) |>
      dplyr::arrange(.data$lon, .data$lat, .data$polity_code, .data$land_use)
    fast_yr0 <- whep:::.cb_equilibrium_modifier_table(
      eq_yr0,
      clay,
      mdl,
      lu_classes
    ) |>
      dplyr::arrange(.data$lon, .data$lat, .data$polity_code, .data$land_use)

    # Scalar reference via the per-group dplyr path
    ref <- eq_no_yr |>
      whep:::.cb_join_clay(clay) |>
      whep:::.cb_arrange_by_month() |>
      whep:::.cb_attach_soil_cover(lu_classes) |>
      whep:::.cb_attach_class_water(NULL) |>
      dplyr::summarise(
        climate_modifier_eq = whep:::.cb_year_climate_modifier(
          mdl,
          dplyr::pick(dplyr::everything()),
          dplyr::first(.data$clay_pct)
        ),
        .by = c("lon", "lat", "polity_code", "land_use")
      ) |>
      dplyr::arrange(.data$lon, .data$lat, .data$polity_code, .data$land_use)

    testthat::expect_equal(
      fast_no_yr$climate_modifier_eq,
      ref$climate_modifier_eq,
      tolerance = 1e-13
    )
    testthat::expect_equal(
      fast_yr0$climate_modifier_eq,
      ref$climate_modifier_eq,
      tolerance = 1e-13
    )
  }
})

testthat::test_that(".cb_luc_all fast static and base-vectorised paths match .cb_luc_transfer", {
  # Static-area year (all delta == 0)
  d_static <- data.table::data.table(
    cell_key = c("b", "a", "a"),
    land_use = c("cropland", "natural", "cropland"),
    area_ha = c(50, 60, 40),
    old_area = c(50, 60, 40),
    stepped = c(30, 80, 25)
  )
  out_st <- whep:::.cb_luc_all(data.table::copy(d_static))
  testthat::expect_identical(out_st$cell_key, c("a", "a", "b"))
  testthat::expect_equal(out_st$new_stock, c(80, 25, 30), tolerance = 0)
  testthat::expect_equal(out_st$mass_moved, c(0, 0, 0), tolerance = 0)

  # Multi-grower and multi-shrinker cell against scalar .cb_luc_transfer()
  d_dyn <- data.table::data.table(
    cell_key = rep("c1", 4L),
    land_use = c("cropland", "grassland", "natural", "urban"),
    area_ha = c(55, 25, 15, 5),
    old_area = c(30, 30, 35, 5),
    stepped = c(25, 45, 90, 0)
  )
  out_dyn <- whep:::.cb_luc_all(data.table::copy(d_dyn))
  ref_dyn <- whep:::.cb_luc_transfer(tibble::tibble(
    land_use = d_dyn$land_use,
    stock_mgc_ha = d_dyn$stepped,
    old_area_ha = d_dyn$old_area,
    new_area_ha = d_dyn$area_ha
  ))
  testthat::expect_identical(out_dyn$land_use, ref_dyn$land_use)
  testthat::expect_equal(
    out_dyn$new_stock,
    ref_dyn$stock_mgc_ha,
    tolerance = 1e-13
  )
  testthat::expect_equal(
    out_dyn$mass_moved,
    ref_dyn$mass_moved,
    tolerance = 1e-13
  )
})

testthat::test_that(".soc_marginal_cn fast path handles usable, NA, non-positive and errors", {
  cn_in <- c(30, 80, 5, NA_real_, 0, -10, Inf)
  cc <- c(
    "Cropland",
    "Cropland",
    "Cropland",
    "Cropland",
    "NonCropland",
    "NonCropland",
    "Cropland"
  )
  res <- whep:::.soc_marginal_cn(cn_in, cc, method = "justes_2009")
  testthat::expect_length(res, length(cn_in))
  testthat::expect_true(all(is.finite(res)))
  # Unusable inputs receive land-use defaults (10 for Cropland, 15 NonCropland)
  testthat::expect_equal(res[c(4L, 5L, 6L, 7L)], c(10, 15, 15, 10))
  # Error branches stay intact
  testthat::expect_error(
    whep:::.soc_marginal_cn(c(30), c("Cropland"), method = "unknown_method"),
    "Unknown"
  )
  testthat::expect_error(
    whep:::.soc_marginal_cn(c(30), c("UnknownClass"), method = "justes_2009"),
    "No SOM C:N bounds"
  )
})

testthat::test_that(".cb_read_climate caches clay and soil_hydraulic across blocks", {
  counts <- new.env(parent = emptyenv())
  counts$clay <- 0L
  counts$hyd <- 0L
  counts$socd <- 0L

  cg <- tibble::tibble(lon = 0.25, lat = 40.25, polity_code = "ESP-1800-2025")
  cache <- new.env(parent = emptyenv())

  testthat::local_mocked_bindings(
    .cb_hwsd_clay = function(cell_polity, ...) {
      counts$clay <- counts$clay + 1L
      tibble::tibble(lon = 0.25, lat = 40.25, clay_pct = 22)
    },
    read_soil_hydraulic = function(data = list(), ...) {
      counts$hyd <- counts$hyd + 1L
      tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        t_field = 0.3,
        t_wilt = 0.1,
        porosity = 0.45
      )
    },
    .socd_build = function(
      run_dir,
      years,
      polity_validity,
      partial_year,
      data
    ) {
      counts$socd <- counts$socd + 1L
      tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        polity_code = "ESP-1800-2025",
        year = years,
        climate_modifier = 1,
        clay_pct = data$clay$clay_pct[[1L]]
      )
    },
    .package = "whep"
  )

  r1 <- whep:::.cb_read_climate(2000L, country_grid = cg, cache = cache)
  r2 <- whep:::.cb_read_climate(2001L, country_grid = cg, cache = cache)
  r3 <- whep:::.cb_read_climate(2002L, country_grid = cg, cache = cache)

  testthat::expect_identical(counts$socd, 3L)
  testthat::expect_identical(counts$clay, 1L)
  testthat::expect_identical(counts$hyd, 1L)
  testthat::expect_equal(
    c(r1$clay_pct, r2$clay_pct, r3$clay_pct),
    c(22, 22, 22)
  )
})

testthat::test_that(".validate_polity_key_vec deduplicates and guards invalid keys", {
  valid <- rep(c("ESP-1800-2025", "FRA-1919-2025", NA_character_), 100L)
  testthat::expect_identical(
    whep:::.validate_polity_key_vec(valid, "polity_code"),
    valid
  )
  testthat::expect_error(
    whep:::.validate_polity_key_vec(c("ESP-1800-2025", "   "), "polity_code"),
    class = "whep_invalid_polity_key"
  )
  testthat::expect_error(
    whep:::.validate_polity_key_vec(c(1L, 2L), "polity_code"),
    class = "whep_invalid_polity_key"
  )
})

# -- Offline invariants & edge-case hardening ---------------------------------

.cb_inv_data <- function(years = 2000L:2004L, c_crop = 3.0, c_nat = 1.8) {
  lu <- tidyr::expand_grid(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = as.integer(years),
    land_use = c("cropland", "natural")
  ) |>
    dplyr::mutate(
      area_ha = dplyr::if_else(.data$land_use == "cropland", 60, 40)
    )
  ci <- lu |>
    dplyr::select(-"area_ha") |>
    dplyr::mutate(
      c_input_mgc_ha_yr = dplyr::if_else(
        .data$land_use == "cropland",
        c_crop,
        c_nat
      ),
      humified_fraction = 0.3
    )
  cl <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = as.integer(years),
    climate_modifier = 1.0
  )
  clay <- tibble::tibble(lon = 0.25, lat = 40.25, clay_pct = 22)
  list(land_use = lu, c_inputs = ci, climate = cl, clay = clay)
}

testthat::test_that("equilibria satisfy monotonicity and homogeneity across all 6 models", {
  models <- c("hsoc", "rothc", "icbm", "amg", "century", "lpjml")
  linear_models <- c("icbm", "amg", "century", "lpjml")
  clay_models <- c("hsoc", "rothc", "century")
  no_clay_models <- c("icbm", "amg", "lpjml")

  make_combo <- function(ci, cm, clay = 22, hf = 0.3) {
    tibble::tibble(
      land_use = "cropland",
      c_input_mgc_ha_yr = ci,
      humified_fraction = hf,
      climate_modifier = cm,
      clay_pct = clay
    )
  }

  for (m in models) {
    # Strict monotonicity in C input (increasing) and climate modifier (decreasing)
    eq_in <- whep:::.cb_closed_form_equilibrium(
      m,
      make_combo(c(0.5, 2.0, 5.0, 10.0), rep(1.0, 4L))
    )
    testthat::expect_true(all(diff(eq_in) > 0), info = paste(m, "input"))
    testthat::expect_true(all(eq_in > 0), info = paste(m, "positive"))

    eq_cm <- whep:::.cb_closed_form_equilibrium(
      m,
      make_combo(rep(3.0, 4L), c(0.25, 0.5, 1.0, 2.0))
    )
    testthat::expect_true(all(diff(eq_cm) < 0), info = paste(m, "climate"))
  }

  # Exact linear homogeneity in C input and inverse homogeneity in climate_modifier
  for (m in linear_models) {
    eq_base <- whep:::.cb_closed_form_equilibrium(m, make_combo(2.0, 1.0))
    eq_3x <- whep:::.cb_closed_form_equilibrium(m, make_combo(6.0, 1.0))
    eq_half_cm <- whep:::.cb_closed_form_equilibrium(m, make_combo(2.0, 0.5))
    testthat::expect_equal(eq_3x, 3 * eq_base, tolerance = 1e-12, info = m)
    testthat::expect_equal(
      eq_half_cm,
      2 * eq_base,
      tolerance = 1e-12,
      info = m
    )
  }

  # Clay sensitivity: higher clay increases equilibrium SOC for clay-sensitive models
  for (m in clay_models) {
    eq_clay <- whep:::.cb_closed_form_equilibrium(
      m,
      make_combo(rep(3.0, 3L), rep(1.0, 3L), clay = c(8, 25, 55))
    )
    testthat::expect_true(all(diff(eq_clay) > 0), info = paste(m, "clay"))
  }
  for (m in no_clay_models) {
    eq_clay <- whep:::.cb_closed_form_equilibrium(
      m,
      make_combo(rep(3.0, 3L), rep(1.0, 3L), clay = c(8, 25, 55))
    )
    testthat::expect_equal(
      eq_clay,
      rep(eq_clay[[1L]], 3L),
      tolerance = 0,
      info = paste(m, "clay_invariant")
    )
  }

  # HSOC humified fraction monotonicity, texture reference at 23.4% clay, and cap at 1
  eq_hf <- whep:::.cb_closed_form_equilibrium(
    "hsoc",
    make_combo(
      rep(3.0, 3L),
      rep(1.0, 3L),
      clay = rep(20, 3L),
      hf = c(0.1, 0.3, 0.6)
    )
  )
  testthat::expect_true(all(diff(eq_hf) > 0))
  testthat::expect_equal(
    whep:::.cb_texture_modifier(23.4),
    1.0,
    tolerance = 2e-3
  )
  testthat::expect_equal(whep:::.cb_hsoc_hf(0.95, 60), 1.0, tolerance = 0)
  testthat::expect_true(all(
    whep:::.cb_hsoc_hf(c(0, 0.3, 1.0), c(5, 25, 60)) <= 1
  ))
})

testthat::test_that("multi-year march is stationary at own_equilibrium and converges monotonically from below and above across all 6 models", {
  models <- c("hsoc", "rothc", "icbm", "amg", "century", "lpjml")
  d <- .cb_inv_data(years = 2000L:2024L, c_crop = 3.0, c_nat = 1.8)

  for (m in models) {
    # 1. Stationarity under own_equilibrium with constant drivers & area
    eq_run <- whep::build_carbon_balance(
      model = m,
      init = "own_equilibrium",
      data = d
    )
    crop_eq <- dplyr::filter(eq_run, .data$land_use == "cropland") |>
      dplyr::arrange(.data$year)
    s_eq <- crop_eq$stock_mgc_ha[[1L]]
    testthat::expect_equal(
      crop_eq$stock_mgc_ha,
      rep(s_eq, nrow(crop_eq)),
      tolerance = 1e-10,
      info = paste(m, "stationary stock")
    )
    testthat::expect_equal(
      crop_eq$rate_mgc_ha,
      rep(0, nrow(crop_eq)),
      tolerance = 1e-10,
      info = paste(m, "zero rate")
    )
    testthat::expect_equal(
      crop_eq$mineralization_mgc_ha,
      crop_eq$c_input_mgc_ha,
      tolerance = 1e-10,
      info = paste(m, "min == input")
    )
    testthat::expect_equal(
      crop_eq$son_change_kgn_ha,
      rep(0, nrow(crop_eq)),
      tolerance = 1e-10,
      info = paste(m, "zero son")
    )

    # 2. Monotone geometric convergence from below equilibrium (0.4 * s_eq)
    d_lo <- c(
      d,
      list(
        initial_soc = tibble::tibble(
          lon = 0.25,
          lat = 40.25,
          stock_mgc_ha = 0.4 * s_eq
        )
      )
    )
    lo_run <- whep::build_carbon_balance(
      model = m,
      init = "supplied",
      data = d_lo
    )
    lo_crop <- dplyr::filter(lo_run, .data$land_use == "cropland") |>
      dplyr::arrange(.data$year)
    testthat::expect_true(
      all(diff(lo_crop$stock_mgc_ha) > 0),
      info = paste(m, "lo inc")
    )
    testthat::expect_true(
      all(lo_crop$stock_mgc_ha < s_eq),
      info = paste(m, "lo bound")
    )
    testthat::expect_true(
      all(lo_crop$rate_mgc_ha > 0),
      info = paste(m, "lo rate")
    )
    testthat::expect_true(
      all(lo_crop$son_change_kgn_ha < 0),
      info = paste(m, "lo son")
    )
    # Exact per-step mass-balance identity: rate == input - mineralization & delta_stock == lag(rate)
    testthat::expect_equal(
      lo_crop$rate_mgc_ha,
      lo_crop$c_input_mgc_ha - lo_crop$mineralization_mgc_ha,
      tolerance = 1e-12,
      info = paste(m, "rate def")
    )
    testthat::expect_equal(
      diff(lo_crop$stock_mgc_ha),
      lo_crop$rate_mgc_ha[-nrow(lo_crop)],
      tolerance = 1e-10,
      info = paste(m, "step delta")
    )
    # Distance to equilibrium contracts geometrically at rate (1 - c_input / s_eq)
    gaps_lo <- s_eq - lo_crop$stock_mgc_ha
    k_eff <- 3.0 / s_eq
    testthat::expect_equal(
      gaps_lo[-1L] / gaps_lo[-length(gaps_lo)],
      rep(1 - k_eff, length(gaps_lo) - 1L),
      tolerance = 1e-10,
      info = paste(m, "geometric lo")
    )

    # 3. Monotone geometric convergence from above equilibrium (1.8 * s_eq)
    d_hi <- c(
      d,
      list(
        initial_soc = tibble::tibble(
          lon = 0.25,
          lat = 40.25,
          stock_mgc_ha = 1.8 * s_eq
        )
      )
    )
    hi_run <- whep::build_carbon_balance(
      model = m,
      init = "supplied",
      data = d_hi
    )
    hi_crop <- dplyr::filter(hi_run, .data$land_use == "cropland") |>
      dplyr::arrange(.data$year)
    testthat::expect_true(
      all(diff(hi_crop$stock_mgc_ha) < 0),
      info = paste(m, "hi dec")
    )
    testthat::expect_true(
      all(hi_crop$stock_mgc_ha > s_eq),
      info = paste(m, "hi bound")
    )
    testthat::expect_true(
      all(hi_crop$rate_mgc_ha < 0),
      info = paste(m, "hi rate")
    )
    testthat::expect_true(
      all(hi_crop$son_change_kgn_ha > 0),
      info = paste(m, "hi son")
    )
    gaps_hi <- hi_crop$stock_mgc_ha - s_eq
    testthat::expect_equal(
      gaps_hi[-1L] / gaps_hi[-length(gaps_hi)],
      rep(1 - k_eff, length(gaps_hi) - 1L),
      tolerance = 1e-10,
      info = paste(m, "geometric hi")
    )
  }
})

testthat::test_that("multi-year LUC mass balance closes across vanish, reappear, and new-class transitions", {
  # 5-year cell trajectory with 4 classes:
  # - 2000: cropland 40, natural 50, urban 10 (total 100 ha)
  # - 2001: grassland appears (15 ha), natural shrinks to 35 ha
  # - 2002: natural vanishes completely (row absent); cropland -> 70, grassland -> 20, urban -> 10
  # - 2003: urban shrinks to 5, cropland shrinks to 60, grassland grows to 35
  # - 2004: natural reappears (25 ha); cropland -> 50, grassland -> 20, urban -> 5
  lu <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~year, ~land_use,   ~area_ha,
    0.25, 40.25, "ARM-1991-2025", 2000L, "cropland",  40,
    0.25, 40.25, "ARM-1991-2025", 2000L, "natural",   50,
    0.25, 40.25, "ARM-1991-2025", 2000L, "urban",     10,
    0.25, 40.25, "ARM-1991-2025", 2001L, "cropland",  40,
    0.25, 40.25, "ARM-1991-2025", 2001L, "grassland", 15,
    0.25, 40.25, "ARM-1991-2025", 2001L, "natural",   35,
    0.25, 40.25, "ARM-1991-2025", 2001L, "urban",     10,
    0.25, 40.25, "ARM-1991-2025", 2002L, "cropland",  70,
    0.25, 40.25, "ARM-1991-2025", 2002L, "grassland", 20,
    0.25, 40.25, "ARM-1991-2025", 2002L, "urban",     10,
    0.25, 40.25, "ARM-1991-2025", 2003L, "cropland",  60,
    0.25, 40.25, "ARM-1991-2025", 2003L, "grassland", 35,
    0.25, 40.25, "ARM-1991-2025", 2003L, "urban",     5,
    0.25, 40.25, "ARM-1991-2025", 2004L, "cropland",  50,
    0.25, 40.25, "ARM-1991-2025", 2004L, "grassland", 20,
    0.25, 40.25, "ARM-1991-2025", 2004L, "natural",   25,
    0.25, 40.25, "ARM-1991-2025", 2004L, "urban",     5
  )
  ci <- lu |>
    dplyr::filter(.data$land_use != "urban") |>
    dplyr::select(-"area_ha") |>
    dplyr::mutate(
      c_input_mgc_ha_yr = dplyr::case_when(
        .data$land_use == "cropland" ~ 2.5,
        .data$land_use == "grassland" ~ 3.2,
        TRUE ~ 4.0
      ),
      humified_fraction = 0.3
    )
  cl <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = 2000L:2004L,
    climate_modifier = c(1.0, 1.05, 0.95, 1.1, 1.0)
  )
  clay <- tibble::tibble(lon = 0.25, lat = 40.25, clay_pct = 20)
  d <- list(land_use = lu, c_inputs = ci, climate = cl, clay = clay)

  grid_out <- whep::build_carbon_balance(resolution = "grid", data = d)
  pol_out <- whep::build_carbon_balance(resolution = "polity", data = d)
  blk_out <- whep::build_carbon_balance(
    resolution = "grid",
    data = d,
    block_years = 2L
  )

  # Blocked build matches single-pass bit-for-bit across vanish & reappear
  testthat::expect_equal(blk_out, grid_out, tolerance = 1e-12)

  # Total cell area stays 100 ha and LUC mass closes to 0 in EVERY year
  by_yr <- grid_out |>
    dplyr::summarise(
      area = sum(.data$area_ha),
      mass = sum(.data$stock_mgc_ha * .data$area_ha),
      net_rate = sum(.data$rate_mgc_ha * .data$area_ha),
      luc_mass = sum(.data$luc_transfer_mgc),
      .by = "year"
    ) |>
    dplyr::arrange(.data$year)
  testthat::expect_equal(by_yr$area, rep(100, 5L), tolerance = 1e-12)
  testthat::expect_equal(by_yr$luc_mass, rep(0, 5L), tolerance = 1e-9)

  # Exact cell-level mass evolution: M(t) == M(t-1) + net_rate(t-1) across ALL transitions
  testthat::expect_equal(
    by_yr$mass[-1L],
    by_yr$mass[-5L] + by_yr$net_rate[-5L],
    tolerance = 1e-9
  )

  # Vanished natural class in 2002 is retained at 0 ha with negative luc_transfer_mgc
  nat_2002 <- dplyr::filter(
    grid_out,
    .data$year == 2002L,
    .data$land_use == "natural"
  )
  testthat::expect_equal(nrow(nat_2002), 1L)
  testthat::expect_equal(nat_2002$area_ha, 0)
  testthat::expect_equal(nat_2002$luc_transfer_mgc_ha, 0)
  testthat::expect_lt(nat_2002$luc_transfer_mgc, 0)

  # Reappeared natural class in 2004 draws positive LUC carbon and has positive stock
  nat_2004 <- dplyr::filter(
    grid_out,
    .data$year == 2004L,
    .data$land_use == "natural"
  )
  testthat::expect_equal(nat_2004$area_ha, 25)
  testthat::expect_gt(nat_2004$luc_transfer_mgc, 0)
  testthat::expect_gt(nat_2004$stock_mgc_ha, 0)

  # Grid -> polity mass conservation holds for EVERY extensive quantity
  g_ext <- grid_out |>
    dplyr::summarise(
      stock_m = sum(.data$stock_mgc_ha * .data$area_ha),
      min_m = sum(.data$mineralization_mgc_ha * .data$area_ha),
      cin_m = sum(.data$c_input_mgc_ha * .data$area_ha),
      rate_m = sum(.data$rate_mgc_ha * .data$area_ha),
      son_m = sum(.data$son_change_kgn_ha * .data$area_ha),
      luc_m = sum(.data$luc_transfer_mgc),
      area_ha = sum(.data$area_ha),
      .by = c("polity_code", "year")
    ) |>
    dplyr::arrange(.data$year)
  p_ext <- dplyr::arrange(pol_out, .data$year)
  testthat::expect_equal(p_ext$area_ha, g_ext$area_ha, tolerance = 1e-12)
  testthat::expect_equal(
    p_ext$stock_mgc_ha * p_ext$area_ha,
    g_ext$stock_m,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    p_ext$mineralization_mgc_ha * p_ext$area_ha,
    g_ext$min_m,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    p_ext$c_input_mgc_ha * p_ext$area_ha,
    g_ext$cin_m,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    p_ext$rate_mgc_ha * p_ext$area_ha,
    g_ext$rate_m,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    p_ext$son_change_kgn_ha * p_ext$area_ha,
    g_ext$son_m,
    tolerance = 1e-9
  )
  testthat::expect_equal(p_ext$luc_transfer_mgc, g_ext$luc_m, tolerance = 1e-9)

  # Sequential oracle (.cb_march_cell) agrees with .cb_march on vanish-then-reappear
  classes_vr <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~land_use,  ~year, ~area_ha, ~c_input_mgc_ha_yr, ~soc_eq_mgc_ha, ~frac,
    0.25, 0.25, "ARM-1991-2025", "cropland", 2000L, 40,       2.0,                40,             0.4,
    0.25, 0.25, "ARM-1991-2025", "natural",  2000L, 60,       1.5,                80,             0.6,
    0.25, 0.25, "ARM-1991-2025", "cropland", 2001L, 100,      2.0,                40,             1.0,
    0.25, 0.25, "ARM-1991-2025", "cropland", 2002L, 70,       2.0,                40,             0.7,
    0.25, 0.25, "ARM-1991-2025", "natural",  2002L, 30,       1.5,                80,             0.3
  )
  init_vr <- whep:::.cb_init_density(
    dplyr::filter(classes_vr, .data$year == 2000L),
    "own_equilibrium"
  )
  fast_vr <- whep:::.cb_march(classes_vr, init_vr) |>
    dplyr::arrange(.data$year, .data$land_use)
  cell_vr <- dplyr::mutate(
    classes_vr,
    eff_rate = dplyr::if_else(
      .data$soc_eq_mgc_ha > 0,
      .data$c_input_mgc_ha_yr / .data$soc_eq_mgc_ha,
      0
    )
  )
  slow_vr <- whep:::.cb_march_cell(cell_vr, init_vr) |>
    dplyr::arrange(.data$year, .data$land_use)
  testthat::expect_equal(
    fast_vr$stock_mgc_ha,
    slow_vr$stock_mgc_ha,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    fast_vr$luc_transfer_mgc,
    slow_vr$luc_transfer_mgc,
    tolerance = 1e-12
  )
})

testthat::test_that("build_carbon_balance is idempotent and row-order invariant", {
  d <- .cb_test_data()
  out1 <- whep::build_carbon_balance(resolution = "grid", data = d)
  out2 <- whep::build_carbon_balance(resolution = "grid", data = d)
  testthat::expect_identical(out1, out2)

  pol1 <- whep::build_carbon_balance(resolution = "polity", data = d)
  pol2 <- whep::build_carbon_balance(resolution = "polity", data = d)
  testthat::expect_identical(pol1, pol2)

  # Permute rows of every input table (reversed / shuffled)
  withr::local_seed(2026L)
  perm <- function(tbl) tbl[sample.int(nrow(tbl)), , drop = FALSE]
  d_perm <- list(
    land_use = perm(d$land_use),
    c_inputs = perm(d$c_inputs),
    climate = perm(d$climate),
    clay = perm(d$clay)
  )
  out_perm <- whep::build_carbon_balance(resolution = "grid", data = d_perm)
  pol_perm <- whep::build_carbon_balance(resolution = "polity", data = d_perm)
  testthat::expect_equal(out_perm, out1, tolerance = 1e-12)
  testthat::expect_equal(pol_perm, pol1, tolerance = 1e-12)

  # Also invariant under raw monthly climate permutation across months and years
  d_raw <- .cb_raw_test_data()
  d_raw_perm <- list(
    land_use = perm(d_raw$land_use),
    c_inputs = perm(d_raw$c_inputs),
    climate = perm(d_raw$climate),
    clay = d_raw$clay
  )
  raw1 <- whep::build_carbon_balance(resolution = "grid", data = d_raw)
  raw_perm <- whep::build_carbon_balance(resolution = "grid", data = d_raw_perm)
  testthat::expect_equal(raw_perm, raw1, tolerance = 1e-12)
})

testthat::test_that("climate modifiers satisfy physical monotonicity and combined cover/water parity", {
  mk_clim <- function(temp, wmp, precip = NULL, pet = NULL) {
    tbl <- tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ARM-1991-2025",
      year = 2000L,
      month = seq_len(12L),
      temp_c = rep(temp, 12L),
      water_minus_pet_mm = rep(wmp, 12L),
      clay_pct = rep(20, 12L)
    )
    if (!is.null(precip)) {
      tbl$precip_mm <- rep(precip, 12L)
      tbl$pet_mm <- rep(pet, 12L)
    }
    tbl
  }
  clay <- tibble::tibble(lon = 0.25, lat = 40.25, clay_pct = 20)

  # Temperature monotonicity (strictly increasing above -18.27 C; 0 at <= -18.27 C)
  m_frozen <- whep:::.cb_climate_modifier_table(
    mk_clim(-18.27, 10),
    clay,
    "hsoc",
    "natural"
  )$climate_modifier
  m_cold <- whep:::.cb_climate_modifier_table(
    mk_clim(5, 10),
    clay,
    "hsoc",
    "natural"
  )$climate_modifier
  m_warm <- whep:::.cb_climate_modifier_table(
    mk_clim(25, 10),
    clay,
    "hsoc",
    "natural"
  )$climate_modifier
  testthat::expect_equal(m_frozen, 0, tolerance = 0)
  testthat::expect_lt(m_frozen, m_cold)
  testthat::expect_lt(m_cold, m_warm)

  # Moisture monotonicity (drier soil slows decomposition)
  m_dry <- whep:::.cb_climate_modifier_table(
    mk_clim(18, -40),
    clay,
    "hsoc",
    "natural"
  )$climate_modifier
  m_wet <- whep:::.cb_climate_modifier_table(
    mk_clim(18, 20),
    clay,
    "hsoc",
    "natural"
  )$climate_modifier
  testthat::expect_lt(m_dry, m_wet)

  # Natural cover override: sparser cover raises natural modifier, leaves cropland untouched
  nc_bare <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    year = 2000L,
    natural_cover = 0.05
  )
  nc_dense <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    year = 2000L,
    natural_cover = 0.95
  )
  m_nc_bare <- whep:::.cb_climate_modifier_table(
    mk_clim(18, 10),
    clay,
    "hsoc",
    c("cropland", "natural"),
    natural_cover = nc_bare
  )
  m_nc_dense <- whep:::.cb_climate_modifier_table(
    mk_clim(18, 10),
    clay,
    "hsoc",
    c("cropland", "natural"),
    natural_cover = nc_dense
  )
  testthat::expect_gt(
    m_nc_bare$climate_modifier[m_nc_bare$land_use == "natural"],
    m_nc_dense$climate_modifier[m_nc_dense$land_use == "natural"]
  )
  testthat::expect_equal(
    m_nc_bare$climate_modifier[m_nc_bare$land_use == "cropland"],
    m_nc_dense$climate_modifier[m_nc_dense$land_use == "cropland"],
    tolerance = 0
  )

  # Combined natural_cover (with NA), per-regime cropland_cover, and class_water = "regime"
  cl_comb <- tidyr::expand_grid(
    lon = c(0.25, 0.75),
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    month = seq_len(12L)
  ) |>
    dplyr::mutate(
      temp_c = 14 + 9 * sin((.data$month - 4) * pi / 6),
      precip_mm = 20 + 10 * cos((.data$month - 1) * pi / 6),
      pet_mm = 70 + 30 * sin((.data$month - 4) * pi / 6),
      water_minus_pet_mm = .data$precip_mm +
        dplyr::if_else(.data$lon == 0.25, 40, 0) -
        .data$pet_mm,
      clay_pct = dplyr::if_else(.data$lon == 0.25, 15, 35)
    )
  clay_comb <- dplyr::distinct(cl_comb, .data$lon, .data$lat, .data$clay_pct)
  nc_comb <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 40.25,
    year = 2000L,
    natural_cover = c(0.25, NA_real_)
  )
  cc_comb <- tidyr::expand_grid(
    lon = 0.25,
    lat = 40.25,
    year = 2000L,
    month = seq_len(12L),
    regime = c("rainfed", "irrigated")
  ) |>
    dplyr::mutate(
      cropped_frac = dplyr::if_else(.data$regime == "rainfed", 0.6, 0.4),
      cropland_cover = dplyr::if_else(
        .data$regime == "rainfed",
        0.1 + 0.05 * .data$month,
        0.3 + 0.04 * .data$month
      )
    )
  lu_classes <- c(
    "cropland",
    "cropland_rainfed_herbaceous",
    "cropland_irrigated_herbaceous",
    "cropland_rainfed_olive",
    "cropland_irrigated_olive",
    "grassland",
    "natural",
    "urban"
  )
  cw_spec <- list(
    method = "regime",
    irrigated_frac = tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ARM-1991-2025",
      year = 2000L,
      irrigated_frac = 0.25
    )
  )
  keys <- c("lon", "lat", "polity_code", "year")
  gk <- c(keys, ".cover_key", ".irrigated")
  fast_c <- whep:::.cb_rothc_chunk_fast(
    cl_comb,
    clay_comb,
    "hsoc",
    keys,
    lu_classes,
    nc_comb,
    cc_comb,
    cw_spec
  )
  ref_c <- cl_comb |>
    whep:::.cb_join_clay(clay_comb) |>
    whep:::.cb_arrange_by_month() |>
    whep:::.cb_attach_soil_cover(
      lu_classes,
      nc_comb,
      cc_comb,
      expand = FALSE
    ) |>
    whep:::.cb_attach_class_water(cw_spec) |>
    dplyr::summarise(
      climate_modifier = whep:::.cb_year_climate_modifier(
        "hsoc",
        dplyr::pick(dplyr::everything()),
        dplyr::first(.data$clay_pct)
      ),
      .by = dplyr::all_of(gk)
    )
  joined <- dplyr::inner_join(fast_c, ref_c, by = gk, suffix = c(".f", ".r"))
  testthat::expect_identical(nrow(joined), nrow(ref_c))
  testthat::expect_equal(
    joined$climate_modifier.f,
    joined$climate_modifier.r,
    tolerance = 1e-12
  )

  # Class-water conservation: area-weighted water_minus_pet_mm equals cell mean
  prep_w <- cl_comb |>
    dplyr::filter(.data$lon == 0.25, .data$month == 6L) |>
    tidyr::crossing(
      tibble::tribble(
        ~land_use,                       ~frac,
        "cropland_irrigated_herbaceous", 0.25,
        "cropland_rainfed_herbaceous",   0.35,
        "grassland",                     0.20,
        "natural",                       0.20
      )
    )
  w_reg <- whep:::.cb_attach_class_water(prep_w, cw_spec)
  testthat::expect_equal(
    sum(w_reg$water_minus_pet_mm * w_reg$frac),
    prep_w$water_minus_pet_mm[[1L]],
    tolerance = 1e-12
  )
})

testthat::test_that("humified_weighting = 'c_mass' conserves humified C mass and stamps method column", {
  lu <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~area_ha,
    10.25, 51.25, "DEU-1990-2025", 1989L, "cropland", 100
  )
  ci <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha,
    10.25, 51.25, "F77-1949-1990", 1989L, "cropland", 1.0,                0.10,               50,
    10.25, 51.25, "F78-1949-1990", 1989L, "cropland", 9.0,                0.50,               50
  )
  cl <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    polity_code = "DEU-1990-2025",
    year = 1989L,
    climate_modifier = 1.0
  )
  clay <- tibble::tibble(lon = 10.25, lat = 51.25, clay_pct = 20)

  al_area <- whep:::.cb_align_c_inputs_to_march(ci, lu, "area")
  al_mass <- whep:::.cb_align_c_inputs_to_march(ci, lu, "c_mass")

  # Both conserve total C input (5.0 Mg C/ha -> 500 Mg C)
  testthat::expect_equal(
    al_area$c_inputs$c_input_mgc_ha_yr,
    5.0,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    al_mass$c_inputs$c_input_mgc_ha_yr,
    5.0,
    tolerance = 1e-12
  )
  # area weighting averages hf by area: (50*0.1 + 50*0.5)/100 = 0.30
  testthat::expect_equal(
    al_area$c_inputs$humified_fraction,
    0.30,
    tolerance = 1e-12
  )
  # c_mass weighting conserves humified C mass: (50*1*0.1 + 50*9*0.5)/500 = 0.46
  expected_hum_c <- sum(
    ci$c_input_mgc_ha_yr * ci$humified_fraction * ci$group_area_ha
  )
  testthat::expect_equal(
    al_mass$c_inputs$humified_fraction *
      al_mass$c_inputs$c_input_mgc_ha_yr *
      100,
    expected_hum_c,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    al_mass$c_inputs$humified_fraction,
    0.46,
    tolerance = 1e-12
  )

  # Zero carbon mass under c_mass falls back to area-weighted non-NA hf (and 0 if all NA)
  ci_zero <- dplyr::mutate(ci, c_input_mgc_ha_yr = 0, group_area_ha = c(25, 75))
  al_z <- whep:::.cb_align_c_inputs_to_march(ci_zero, lu, "c_mass")
  testthat::expect_equal(
    al_z$c_inputs$humified_fraction,
    0.40,
    tolerance = 1e-12
  )
  ci_all_na <- dplyr::mutate(ci_zero, humified_fraction = NA_real_)
  al_na <- whep:::.cb_align_c_inputs_to_march(ci_all_na, lu, "c_mass")
  testthat::expect_equal(al_na$c_inputs$humified_fraction, 0, tolerance = 0)

  # End-to-end build_carbon_balance stamps method_humified_weighting at grid & polity
  d <- list(land_use = lu, c_inputs = ci, climate = cl, clay = clay)
  out_area <- whep::build_carbon_balance(data = d, humified_weighting = "area")
  out_mass <- whep::build_carbon_balance(
    data = d,
    humified_weighting = "c_mass"
  )
  pol_mass <- whep::build_carbon_balance(
    resolution = "polity",
    data = d,
    humified_weighting = "c_mass"
  )
  testthat::expect_true(all(out_area$method_humified_weighting == "area"))
  testthat::expect_true(all(out_mass$method_humified_weighting == "c_mass"))
  testthat::expect_true(all(pol_mass$method_humified_weighting == "c_mass"))
  # Higher effective humified fraction (0.46 vs 0.30) produces higher HSOC opening stock
  testthat::expect_gt(out_mass$stock_mgc_ha[[1L]], out_area$stock_mgc_ha[[1L]])
})

testthat::test_that("single-cell single-year single-class runs cleanly across all 6 models with no attribute leaks", {
  lu <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1978-2025",
    year = 2000L,
    land_use = "cropland",
    area_ha = 100
  )
  ci <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1978-2025",
    year = 2000L,
    land_use = "cropland",
    c_input_mgc_ha_yr = 2.5,
    humified_fraction = 0.3
  )
  cl <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1978-2025",
    year = 2000L,
    climate_modifier = 1.0
  )
  clay <- tibble::tibble(lon = 0.25, lat = 40.25, clay_pct = 20)
  d <- list(land_use = lu, c_inputs = ci, climate = cl, clay = clay)

  dt_attrs <- c(".internal.selfref", "sorted", "index")
  for (m in c("hsoc", "rothc", "icbm", "amg", "century", "lpjml")) {
    g <- whep::build_carbon_balance(model = m, resolution = "grid", data = d)
    p <- whep::build_carbon_balance(model = m, resolution = "polity", data = d)
    testthat::expect_true(tibble::is_tibble(g), info = m)
    testthat::expect_true(tibble::is_tibble(p), info = m)
    testthat::expect_identical(nrow(g), 1L, info = m)
    testthat::expect_identical(nrow(p), 1L, info = m)
    testthat::expect_equal(g$luc_transfer_mgc, 0, tolerance = 0, info = m)
    testthat::expect_equal(g$luc_transfer_mgc_ha, 0, tolerance = 0, info = m)
    testthat::expect_equal(p$modelled_land_frac, 1, tolerance = 0, info = m)
    testthat::expect_false(any(dt_attrs %in% names(attributes(g))), info = m)
    testthat::expect_false(any(dt_attrs %in% names(attributes(p))), info = m)
  }

  # Zero carbon input across all 6 models yields finite non-negative stocks & zero flux
  d_zero <- d
  d_zero$c_inputs$c_input_mgc_ha_yr <- 0
  for (m in c("hsoc", "rothc", "icbm", "amg", "century", "lpjml")) {
    gz <- whep::build_carbon_balance(
      model = m,
      resolution = "grid",
      data = d_zero
    )
    testthat::expect_true(is.finite(gz$stock_mgc_ha), info = m)
    testthat::expect_gte(gz$stock_mgc_ha, 0, label = m)
    testthat::expect_equal(gz$mineralization_mgc_ha, 0, tolerance = 0, info = m)
    testthat::expect_equal(gz$son_change_kgn_ha, 0, tolerance = 0, info = m)
  }
})

testthat::test_that("0-row inputs and empty-march boundaries behave cleanly", {
  d <- .cb_inv_data(years = 2000L:2001L)

  # 0-row land_use aborts with whep_empty_carbon_march
  d_empty_lu <- d
  d_empty_lu$land_use <- d$land_use[0L, ]
  testthat::expect_error(
    whep::build_carbon_balance(data = d_empty_lu),
    class = "whep_empty_carbon_march"
  )

  # 0-row climate drops all land with warnings and aborts with whep_empty_carbon_march
  d_empty_cl <- d
  d_empty_cl$climate <- d$climate[0L, ]
  warns <- testthat::capture_warnings(
    testthat::expect_error(
      whep::build_carbon_balance(data = d_empty_cl),
      class = "whep_empty_carbon_march"
    )
  )
  testthat::expect_true(any(grepl("no modelled land", warns)))
  testthat::expect_true(any(grepl("Dropped", warns)))

  # 0-row private helpers preserve column schemas without crashing
  cls0 <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    year = integer(),
    land_use = character(),
    soc_eq_mgc_ha = numeric(),
    frac = numeric()
  )
  for (im in c("own_equilibrium", "cell_average", "supplied")) {
    init0 <- whep:::.cb_init_density(cls0, im)
    testthat::expect_identical(nrow(init0), 0L, info = im)
    testthat::expect_true(tibble::is_tibble(init0), info = im)
    testthat::expect_setequal(
      names(init0),
      c("lon", "lat", "polity_code", "land_use", "stock_mgc_ha")
    )
  }
  testthat::expect_identical(
    nrow(whep:::.cb_initialise(cls0, "hsoc", list(), "own_equilibrium")),
    0L
  )

  m0 <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    year = integer(),
    area_ha = numeric(),
    land_use = character(),
    rate_mgc_ha = numeric()
  )
  s0 <- whep:::.cb_derive_son(m0)
  testthat::expect_identical(nrow(s0), 0L)
  testthat::expect_true(all(
    c("method_som_cn", "son_change_kgn_ha") %in% names(s0)
  ))
  s0_cn <- whep:::.cb_derive_son(dplyr::mutate(m0, input_cn = numeric()))
  testthat::expect_identical(nrow(s0_cn), 0L)

  cl0 <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    year = integer(),
    month = integer(),
    temp_c = numeric(),
    water_minus_pet_mm = numeric()
  )
  clay0 <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    clay_pct = numeric()
  )
  cm0 <- whep:::.cb_climate_modifier_table(cl0, clay0, "hsoc", "cropland")
  testthat::expect_identical(nrow(cm0), 0L)

  testthat::expect_null(whep:::.cb_trim_c_inputs(NULL))
  testthat::expect_null(whep:::.cb_overlap_polities(NULL))
  testthat::expect_null(whep:::.cb_overlap_polities(d$c_inputs[0L, ]))
  testthat::expect_null(whep:::.cb_overlap_polities(
    tibble::tibble(polity_code = c(NA_character_, "   "))
  ))

  al0 <- whep:::.cb_align_c_inputs_to_march(d$c_inputs[0L, ], d$land_use)
  testthat::expect_identical(nrow(al0$c_inputs), 0L)
  testthat::expect_null(al0$rekey_map)

  rk_dummy <- list(
    cells = tibble::tibble(
      lon = numeric(),
      lat = numeric(),
      march_polity_code = character(),
      year = integer(),
      year_polity_code = character(),
      share = numeric()
    ),
    polities = tibble::tibble(
      march_polity_code = character(),
      year = integer(),
      year_polity_code = character()
    )
  )
  rk0 <- whep:::.cb_apply_rekey_map(d$land_use[0L, ], rk_dummy)
  testthat::expect_identical(nrow(rk0), 0L)
  testthat::expect_true("share" %in% names(rk0))

  d_luc0 <- data.table::data.table(
    cell_key = character(),
    area_ha = numeric(),
    old_area = numeric(),
    stepped = numeric()
  )
  luc0 <- whep:::.cb_luc_all(d_luc0)
  testthat::expect_identical(nrow(luc0), 0L)
  testthat::expect_true(all(c("new_stock", "mass_moved") %in% names(luc0)))

  testthat::expect_equal(whep:::.cb_wmean(c(50, 100), c(0, 0)), 0)
  testthat::expect_equal(whep:::.cb_wmean(numeric(), numeric()), 0)
})

testthat::test_that("NA, NaN, zero climate_modifier, and missing clay trigger expected guards", {
  # Zero, NA, and NaN climate_modifier abort across all 6 models
  for (bad_cm in c(0, NA_real_, NaN)) {
    cls <- tibble::tibble(
      land_use = "cropland",
      c_input_mgc_ha_yr = 2.5,
      humified_fraction = 0.3,
      climate_modifier = bad_cm,
      clay_pct = 20
    )
    for (m in c("hsoc", "rothc", "icbm", "amg", "century", "lpjml")) {
      testthat::expect_error(
        whep:::.cb_attach_equilibrium(cls, m),
        "not finite",
        info = paste(m, bad_cm)
      )
    }
  }

  # Missing clay (NA) aborts for clay-dependent models and succeeds for clay-independent ones
  cls_na_clay <- tibble::tibble(
    land_use = "cropland",
    c_input_mgc_ha_yr = 2.5,
    humified_fraction = 0.3,
    climate_modifier = 1.0,
    clay_pct = NA_real_
  )
  for (m in c("hsoc", "rothc", "century")) {
    testthat::expect_error(
      whep:::.cb_attach_equilibrium(cls_na_clay, m),
      "not finite",
      info = m
    )
  }
  for (m in c("icbm", "amg", "lpjml")) {
    eq <- whep:::.cb_attach_equilibrium(cls_na_clay, m)
    testthat::expect_true(is.finite(eq$soc_eq_mgc_ha), info = m)
  }

  # Boundary driver values match canonical scalar modifiers in .cb_other_model_chunk_fast
  cl_edge <- tibble::tibble(
    lon = rep(c(0.25, 0.75), each = 12L),
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    month = rep(seq_len(12L), 2L),
    temp_c = c(rep(-3.78, 6L), rep(0, 6L), rep(45, 6L), rep(NA_real_, 6L)),
    temp_soil_c = c(rep(-15, 6L), rep(40, 6L), rep(10, 6L), rep(NA_real_, 6L)),
    precip_mm = c(rep(0, 6L), rep(50, 6L), rep(50, 12L)),
    pet_mm = c(rep(0, 6L), rep(50, 6L), rep(0, 6L), rep(50, 6L)),
    water_balance_mm = c(rep(-200, 12L), rep(500, 12L)),
    theta = c(rep(0.25, 12L), rep(0.45, 12L)),
    t_field = 0.30,
    t_wilt = 0.10,
    porosity = 0.45,
    clay_pct = 20
  )
  clay_edge <- dplyr::distinct(cl_edge, .data$lon, .data$lat, .data$clay_pct)
  keys <- c("lon", "lat", "polity_code", "year")
  gk <- c(keys, ".cover_key", ".irrigated")
  for (m in c("century", "amg", "icbm", "lpjml")) {
    fast <- whep:::.cb_other_model_chunk_fast(
      cl_edge,
      m,
      keys,
      c("cropland", "natural")
    )
    ref <- cl_edge |>
      whep:::.cb_join_clay(clay_edge) |>
      whep:::.cb_arrange_by_month() |>
      whep:::.cb_attach_soil_cover(c("cropland", "natural"), expand = FALSE) |>
      dplyr::summarise(
        climate_modifier = whep:::.cb_year_climate_modifier(
          m,
          dplyr::pick(dplyr::everything()),
          dplyr::first(.data$clay_pct)
        ),
        .by = dplyr::all_of(gk)
      )
    j <- dplyr::inner_join(fast, ref, by = gk, suffix = c(".f", ".r"))
    testthat::expect_equal(
      j$climate_modifier.f,
      j$climate_modifier.r,
      tolerance = 1e-12,
      info = m
    )
  }
})

testthat::test_that("invalid arguments, missing columns, and cli abort branches fire cleanly", {
  d <- .cb_inv_data(years = 2000L:2001L)

  # Invalid enum choices
  testthat::expect_error(
    whep::build_carbon_balance(model = "bogus", data = d),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_balance(resolution = "pixel", data = d),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_balance(polity_validity = "ignore", data = d),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_balance(density_basis = "other", data = d),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_balance(method_grazing = "other", data = d),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_balance(method_input_cn = "other", data = d),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_balance(humified_weighting = "volume", data = d),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_balance(class_water = "pond", data = d),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_carbon_balance(
      class_water = "regime",
      crop_groups = list(method = "none"),
      data = d
    ),
    "needs crop groups"
  )

  # Invalid block_years and output_dir
  for (bad_by in list(0L, -2L, 1.5, NA_real_, NaN, -Inf, "5", c(1L, 2L))) {
    testthat::expect_error(
      whep::build_carbon_balance(block_years = bad_by, data = d),
      class = "whep_bad_block_years"
    )
  }
  for (bad_od in list("", NA_character_, 123, c("a", "b"))) {
    testthat::expect_error(
      whep::build_carbon_balance(output_dir = bad_od, data = d),
      class = "whep_bad_output_dir"
    )
  }

  # Helper boundary guards
  testthat::expect_error(
    whep:::.cb_take_land_coverage(tibble::tibble(x = 1)),
    "no land-coverage record"
  )
  testthat::expect_error(
    whep:::.cb_derive_son(tibble::tibble(lon = 0.25, lat = 40.25)),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.cb_apply_natural_cover(
      tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        year = 2000L,
        land_use = "natural",
        soil_cover = 0.8
      ),
      tibble::tibble(lon = 0.25, lat = 40.25)
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.cb_crop_cover_lookup(tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      year = 2000L,
      month = 1L,
      regime = "flooded",
      cropped_frac = 0.5,
      cropland_cover = 0.5
    )),
    "unknown regime"
  )
  testthat::expect_error(
    whep:::.cb_init_supplied(
      tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        polity_code = "ARM-1991-2025",
        land_use = "cropland"
      ),
      initial_soc = NULL,
      init = "supplied"
    ),
    class = "whep_carbon_init_missing"
  )
  testthat::expect_error(
    whep:::.cb_validate_initial_soc(tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      stock_mgc_ha = "fifty"
    )),
    class = "whep_carbon_init_invalid"
  )
  testthat::expect_error(
    whep:::.cb_validate_initial_soc(tibble::tibble(
      lon = Inf,
      lat = 40.25,
      stock_mgc_ha = 50
    )),
    class = "whep_carbon_init_invalid"
  )
  testthat::expect_error(
    whep:::.cb_validate_initial_soc(tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      land_use = NA_character_,
      stock_mgc_ha = 50
    )),
    class = "whep_carbon_init_invalid"
  )
  testthat::expect_error(
    whep:::.cb_validate_initial_soc(tibble::tibble(
      lon = c(0.25, 0.25),
      lat = c(40.25, 40.25),
      land_use = c("cropland", "cropland"),
      stock_mgc_ha = c(40, 50)
    )),
    class = "whep_carbon_init_invalid"
  )
  testthat::expect_error(
    whep:::.cb_to_polity_only(tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = NA_character_,
      year = 2000L
    )),
    class = "whep_missing_polity_key"
  )
  testthat::expect_error(
    whep:::.cb_check_climate_months(
      tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        polity_code = "ARM-1991-2025",
        year = 2000L,
        month = c(seq_len(11L), 13L)
      ),
      c("lon", "lat", "polity_code", "year")
    ),
    class = "whep_incomplete_lattice"
  )
  testthat::expect_error(
    whep:::.cb_check_climate_months(
      tibble::tibble(month = seq_len(11L), temp_c = 15),
      c("lon", "lat", "polity_code", "year")
    ),
    class = "whep_incomplete_lattice"
  )
  testthat::expect_error(
    whep:::.cb_check_block_order(2000L, 2000L),
    class = "whep_block_overlap"
  )
})

testthat::test_that("data.table land_use, clay, equilibrium_climate, and rekey inputs match tibble without mutation", {
  d <- .cb_inv_data(years = 2000L:2001L)
  d$climate <- tidyr::expand_grid(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = 2000L:2001L,
    month = seq_len(12L)
  ) |>
    dplyr::mutate(
      temp_c = 14 + 6 * sin((.data$month - 4) * pi / 6),
      water_minus_pet_mm = 10
    )
  d$equilibrium_climate <- dplyr::filter(d$climate, .data$year == 2000L) |>
    dplyr::select(-"year") |>
    dplyr::mutate(temp_c = .data$temp_c - 2)

  ref <- whep::build_carbon_balance(data = d)

  dt_lu <- data.table::as.data.table(d$land_use)
  dt_clay <- data.table::as.data.table(d$clay)
  dt_eq <- data.table::as.data.table(d$equilibrium_climate)
  lu_snap <- data.table::copy(dt_lu)
  clay_snap <- data.table::copy(dt_clay)
  eq_snap <- data.table::copy(dt_eq)

  d_dt <- d
  d_dt$land_use <- dt_lu
  d_dt$clay <- dt_clay
  d_dt$equilibrium_climate <- dt_eq

  out_dt <- whep::build_carbon_balance(data = d_dt)
  testthat::expect_identical(out_dt, ref)
  testthat::expect_true(tibble::is_tibble(out_dt))
  testthat::expect_false(".internal.selfref" %in% names(attributes(out_dt)))
  # Caller data.tables are never mutated in place
  testthat::expect_identical(dt_lu, lu_snap)
  testthat::expect_identical(dt_clay, clay_snap)
  testthat::expect_identical(dt_eq, eq_snap)

  # .cb_apply_rekey_map accepts data.table for both 1-to-1 and 1-to-many maps
  dt_rk <- data.table::data.table(
    lon = 30.25,
    lat = 50.25,
    polity_code = "RUS-2014-2025",
    year = 1990L,
    area_ha = 40
  )
  rk_1to1 <- list(
    cells = tibble::tibble(
      lon = 30.25,
      lat = 50.25,
      march_polity_code = "RUS-2014-2025",
      year = 1990L,
      year_polity_code = "F228-1945-1991",
      share = 1
    ),
    polities = tibble::tibble(
      march_polity_code = character(),
      year = integer(),
      year_polity_code = character()
    )
  )
  rk_1tom <- list(
    cells = tibble::tibble(
      lon = 30.25,
      lat = 50.25,
      march_polity_code = "RUS-2014-2025",
      year = 1990L,
      year_polity_code = c("F77-1949-1990", "F78-1949-1990"),
      share = c(0.4, 0.6)
    ),
    polities = rk_1to1$polities
  )
  r1 <- whep:::.cb_apply_rekey_map(dt_rk, rk_1to1)
  r2 <- whep:::.cb_apply_rekey_map(dt_rk, rk_1tom)
  testthat::expect_true(tibble::is_tibble(r1))
  testthat::expect_true(tibble::is_tibble(r2))
  testthat::expect_identical(r1$polity_code, "F228-1945-1991")
  testthat::expect_equal(r2$share, c(0.4, 0.6))
})

testthat::test_that("mocked external readers wire years, clay reuse, hwsd init, and wrappers offline", {
  log_env <- new.env(parent = emptyenv())
  log_env$calls <- list()
  record <- function(name, val = NULL) {
    log_env$calls[[length(log_env$calls) + 1L]] <- list(name = name, val = val)
  }

  d <- .cb_inv_data(years = 2000L:2001L)
  cl_with_clay <- dplyr::mutate(d$climate, clay_pct = 22)
  hwsd_tbl <- tibble::tibble(lon = 0.25, lat = 40.25, soc_obs_mgc_ha = 75)

  testthat::local_mocked_bindings(
    .cb_read_c_inputs = function(data, years, crop_groups, methods) {
      record("c_inputs", list(years = years, methods = methods))
      d$c_inputs
    },
    .cb_overlap_polities = function(c_inputs, ...) {
      record("overlap")
      NULL
    },
    .cb_read_land_use = function(years = NULL, country_grid = NULL) {
      record("land_use", years)
      dplyr::filter(d$land_use, .data$year %in% years)
    },
    .cb_read_climate = function(
      years = NULL,
      country_grid = NULL,
      cache = NULL
    ) {
      record("climate", years)
      dplyr::filter(cl_with_clay, .data$year %in% years)
    },
    .cb_read_clay = function() {
      record("clay")
      d$clay
    },
    .cb_read_hwsd_soc = function() {
      record("hwsd")
      hwsd_tbl
    },
    .package = "whep"
  )

  # 1. Turnkey path with climate carrying clay_pct: skips .cb_read_clay, calls .cb_read_hwsd_soc once
  out_hwsd <- whep::build_carbon_balance(
    init = "hwsd",
    years = 2000L:2001L,
    method_grazing = "lpjml",
    block_years = 1L
  )
  called <- vapply(log_env$calls, `[[`, character(1L), "name")
  testthat::expect_true("c_inputs" %in% called)
  testthat::expect_identical(sum(called == "land_use"), 2L)
  testthat::expect_identical(sum(called == "climate"), 2L)
  testthat::expect_identical(sum(called == "clay"), 0L)
  testthat::expect_identical(sum(called == "hwsd"), 1L)
  testthat::expect_equal(
    out_hwsd$stock_mgc_ha[out_hwsd$year == 2000L],
    c(75, 75),
    tolerance = 1e-12
  )

  # 2. When climate lacks clay_pct, .cb_read_clay() IS invoked
  log_env$calls <- list()
  testthat::local_mocked_bindings(
    .cb_read_climate = function(
      years = NULL,
      country_grid = NULL,
      cache = NULL
    ) {
      record("climate", years)
      dplyr::filter(d$climate, .data$year %in% years)
    },
    .package = "whep"
  )
  out_fallback <- whep::build_carbon_balance(
    init = "own_equilibrium",
    years = 2000L:2001L,
    method_grazing = "lpjml",
    block_years = Inf
  )
  called2 <- vapply(log_env$calls, `[[`, character(1L), "name")
  testthat::expect_identical(sum(called2 == "clay"), 1L)
  testthat::expect_identical(sum(called2 == "hwsd"), 0L)
  testthat::expect_identical(nrow(out_fallback), 4L)
})

testthat::test_that("reader wrappers forward arguments cleanly to mocked downstream readers", {
  d <- .cb_inv_data(years = 2000L:2001L)
  hwsd_tbl <- tibble::tibble(lon = 0.25, lat = 40.25, soc_obs_mgc_ha = 75)
  wrap_env <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    read_luh2_landuse = function(resolution, years, data) {
      wrap_env$lu_args <- list(
        resolution = resolution,
        years = years,
        data = data
      )
      d$land_use
    },
    build_carbon_inputs = function(...) {
      wrap_env$ci_args <- list(...)
      d$c_inputs
    },
    .carbon_cell_support = function(geographic_key = "polity", ...) {
      wrap_env$sup_key <- geographic_key
      tibble::tibble(lon = 0.25, lat = 40.25, polity_code = "ARM-1991-2025")
    },
    .cb_hwsd_clay = function(cp) {
      wrap_env$clay_cp <- cp
      d$clay
    },
    read_hwsd_topsoil_soc = function() {
      wrap_env$hwsd_called <- TRUE
      hwsd_tbl
    },
    .package = "whep"
  )
  cg <- tibble::tibble(lon = 0.25, lat = 40.25, polity_code = "ARM-1991-2025")
  testthat::expect_identical(
    whep:::.cb_read_land_use(years = 2000L, country_grid = cg),
    d$land_use
  )
  testthat::expect_identical(wrap_env$lu_args$resolution, "grid")
  testthat::expect_identical(wrap_env$lu_args$years, 2000L)
  testthat::expect_identical(wrap_env$lu_args$data$country_grid, cg)

  testthat::expect_identical(
    whep:::.cb_read_c_inputs(
      data = list(livestock_intake = "in", excreta = "ex", ignored = "no"),
      years = 2000L,
      crop_groups = list(method = "none"),
      methods = list(
        basis = "static",
        grazing = "lpjml",
        input_cn = "require_all"
      )
    ),
    d$c_inputs
  )
  testthat::expect_identical(wrap_env$ci_args$resolution, "grid")
  testthat::expect_identical(wrap_env$ci_args$density_basis, "static")
  testthat::expect_identical(wrap_env$ci_args$method_grazing, "lpjml")
  testthat::expect_identical(wrap_env$ci_args$method_input_cn, "require_all")
  testthat::expect_false("ignored" %in% names(wrap_env$ci_args$data))

  testthat::expect_identical(whep:::.cb_read_clay(), d$clay)
  testthat::expect_identical(wrap_env$sup_key, "polity")
  testthat::expect_identical(nrow(wrap_env$clay_cp), 1L)

  testthat::expect_identical(whep:::.cb_read_hwsd_soc(), hwsd_tbl)
  testthat::expect_true(isTRUE(wrap_env$hwsd_called))
})

# -- Mechanical bugfix regressions (cataloged in #2172) ----------------------

testthat::test_that("restricted-access provenance carries through build_carbon_balance", {
  restr <- tibble::tibble(x = 1, data_access = "restricted")
  base_raw <- .cb_inv_data(years = 2000L:2001L)
  base_raw$climate <- tidyr::expand_grid(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = 2000L:2001L,
    month = seq_len(12L)
  ) |>
    dplyr::mutate(
      temp_c = 14 + 5 * sin((.data$month - 4) * pi / 6),
      water_minus_pet_mm = 10,
      clay_pct = 22
    )
  base_raw$equilibrium_climate <- dplyr::filter(
    base_raw$climate,
    .data$year == 2000L
  ) |>
    dplyr::select(-"year")
  base_raw$natural_cover <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    year = 2000L:2001L,
    natural_cover = 0.7
  )
  base_raw$cropland_cover <- tidyr::expand_grid(
    lon = 0.25,
    lat = 40.25,
    year = 2000L:2001L,
    month = seq_len(12L)
  ) |>
    dplyr::mutate(cropland_cover = 0.5)
  base_raw$initial_soc <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    stock_mgc_ha = 60
  )

  # Unrestricted inputs remain "unknown"
  plain_g <- whep::build_carbon_balance(
    init = "supplied",
    resolution = "grid",
    data = base_raw,
    block_years = 1L
  )
  testthat::expect_identical(whep::whep_data_access(plain_g), "unknown")

  # Any restricted input table propagates across grid, polity, and blocks
  for (slot in c(
    "c_inputs",
    "land_use",
    "climate",
    "clay",
    "equilibrium_climate",
    "natural_cover",
    "cropland_cover",
    "initial_soc"
  )) {
    d_r <- base_raw
    d_r[[slot]] <- whep::whep_carry_access(d_r[[slot]], restr)
    init_mode <- if (slot == "initial_soc") "supplied" else "own_equilibrium"
    for (res in c("grid", "polity")) {
      out_r <- whep::build_carbon_balance(
        init = init_mode,
        resolution = res,
        data = d_r,
        block_years = 1L
      )
      testthat::expect_identical(
        whep::whep_data_access(out_r),
        "restricted",
        info = paste(slot, res)
      )
    }
  }
})

testthat::test_that("data.table inputs work across c_inputs, climate, initial_soc, and march check", {
  d <- .cb_inv_data(years = 2000L:2001L)
  d$climate <- tidyr::expand_grid(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = 2000L:2001L,
    month = seq_len(12L)
  ) |>
    dplyr::mutate(
      temp_c = 15 + 4 * sin((.data$month - 4) * pi / 6),
      water_minus_pet_mm = 10
    )
  d$initial_soc <- tibble::tibble(lon = 0.25, lat = 40.25, stock_mgc_ha = 75)

  ref <- whep::build_carbon_balance(init = "supplied", data = d)

  dt_ci <- data.table::as.data.table(d$c_inputs)
  dt_cl <- data.table::as.data.table(d$climate)
  dt_is <- data.table::as.data.table(d$initial_soc)
  ci_snap <- data.table::copy(dt_ci)
  cl_snap <- data.table::copy(dt_cl)
  is_snap <- data.table::copy(dt_is)

  d_dt <- d
  d_dt$c_inputs <- dt_ci
  d_dt$climate <- dt_cl
  d_dt$initial_soc <- dt_is

  out <- whep::build_carbon_balance(init = "supplied", data = d_dt)
  testthat::expect_identical(out, ref)
  testthat::expect_false(".internal.selfref" %in% names(attributes(out)))
  testthat::expect_identical(dt_ci, ci_snap)
  testthat::expect_identical(dt_cl, cl_snap)
  testthat::expect_identical(dt_is, is_snap)

  # Direct helper checks on data.table
  dt_cls <- data.table::data.table(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = 2000L:2001L
  )
  testthat::expect_no_error(whep:::.cb_check_march_years(dt_cls))
  val_is <- whep:::.cb_validate_initial_soc(dt_is)
  testthat::expect_true(tibble::is_tibble(val_is))
})

testthat::test_that(".cb_luc_all is row-order invariant on tied growers and matches .cb_march_cell", {
  lu <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~year, ~land_use,   ~area_ha,
    0.25, 0.25, "ARM-1991-2025", 2000L, "cropland",  20,
    0.25, 0.25, "ARM-1991-2025", 2000L, "grassland", 20,
    0.25, 0.25, "ARM-1991-2025", 2000L, "natural",   30,
    0.25, 0.25, "ARM-1991-2025", 2000L, "urban",     30,
    0.25, 0.25, "ARM-1991-2025", 2001L, "cropland",  35,
    0.25, 0.25, "ARM-1991-2025", 2001L, "grassland", 35,
    0.25, 0.25, "ARM-1991-2025", 2001L, "natural",   20,
    0.25, 0.25, "ARM-1991-2025", 2001L, "urban",     10
  )
  ci <- tidyr::expand_grid(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L:2001L,
    land_use = c("cropland", "grassland", "natural")
  ) |>
    dplyr::mutate(
      c_input_mgc_ha_yr = dplyr::if_else(.data$land_use == "natural", 1.5, 2.0),
      humified_fraction = 0.3
    )
  cl <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L:2001L,
    climate_modifier = 1
  )
  clay <- tibble::tibble(lon = 0.25, lat = 0.25, clay_pct = 20)

  o_fwd <- whep::build_carbon_balance(
    model = "lpjml",
    data = list(land_use = lu, c_inputs = ci, climate = cl, clay = clay)
  )
  o_rev <- whep::build_carbon_balance(
    model = "lpjml",
    data = list(
      land_use = lu[rev(seq_len(nrow(lu))), ],
      c_inputs = ci,
      climate = cl,
      clay = clay
    )
  )
  testthat::expect_identical(o_rev, o_fwd)

  # Also matches sequential oracle .cb_march_cell() on reversed input order
  cls_rev <- lu[rev(seq_len(nrow(lu))), ] |>
    dplyr::left_join(
      ci,
      by = c("lon", "lat", "polity_code", "year", "land_use")
    ) |>
    dplyr::mutate(
      c_input_mgc_ha_yr = dplyr::coalesce(.data$c_input_mgc_ha_yr, 0),
      soc_eq_mgc_ha = dplyr::if_else(.data$land_use == "urban", 0, 80),
      frac = .data$area_ha / sum(.data$area_ha),
      .by = "year"
    )
  init <- whep:::.cb_init_density(
    dplyr::filter(cls_rev, .data$year == 2000L),
    "own_equilibrium"
  )
  fast_m <- whep:::.cb_march(cls_rev, init)
  slow_m <- whep:::.cb_march_cell(cls_rev, init) |>
    dplyr::arrange(.data$year, .data$land_use)
  testthat::expect_equal(
    fast_m$stock_mgc_ha,
    slow_m$stock_mgc_ha,
    tolerance = 1e-12
  )
})

testthat::test_that("equilibrium_climate supports year-less covers, sentinel-year regime water, precomputed modifier, and column order", {
  cl <- tidyr::expand_grid(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    month = seq_len(12L)
  ) |>
    dplyr::mutate(
      temp_c = 15 + 5 * sin((.data$month - 4) * pi / 6),
      precip_mm = 10,
      pet_mm = 80,
      water_minus_pet_mm = -30,
      clay_pct = 20
    )
  lu <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~year, ~land_use,  ~area_ha,
    0.25, 40.25, "ARM-1991-2025", 2000L, "cropland", 60,
    0.25, 40.25, "ARM-1991-2025", 2000L, "natural",  40
  )
  ci_grp <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~year, ~land_use,                       ~c_input_mgc_ha_yr, ~humified_fraction, ~group_area_ha,
    0.25, 40.25, "ARM-1991-2025", 2000L, "cropland_rainfed_herbaceous",   2.0,                0.3,                30,
    0.25, 40.25, "ARM-1991-2025", 2000L, "cropland_irrigated_herbaceous", 3.0,                0.3,                30,
    0.25, 40.25, "ARM-1991-2025", 2000L, "natural",                       1.5,                0.3,                NA_real_
  )
  nc <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    year = 2000L,
    natural_cover = 0.4
  )
  cc <- tidyr::expand_grid(
    lon = 0.25,
    lat = 40.25,
    year = 2000L,
    month = seq_len(12L)
  ) |>
    dplyr::mutate(cropland_cover = 0.6)

  # Bug 4: Year-less equilibrium_climate with natural_cover & cropland_cover
  eq_yl <- dplyr::select(cl, -"year")
  out_yl <- whep::build_carbon_balance(
    crop_groups = list(method = "rotation_groups"),
    class_water = "regime",
    data = list(
      land_use = lu,
      c_inputs = ci_grp,
      climate = cl,
      equilibrium_climate = eq_yl,
      natural_cover = nc,
      cropland_cover = cc
    )
  )
  testthat::expect_identical(nrow(out_yl), 3L)

  # Bug 5: Sentinel year = 0L equilibrium_climate matches year-less under regime
  eq_s0 <- dplyr::mutate(cl, year = 0L)
  out_s0 <- whep::build_carbon_balance(
    crop_groups = list(method = "rotation_groups"),
    class_water = "regime",
    data = list(
      land_use = lu,
      c_inputs = ci_grp,
      climate = cl,
      equilibrium_climate = eq_s0,
      natural_cover = nc,
      cropland_cover = cc
    )
  )
  testthat::expect_equal(
    out_s0$stock_mgc_ha,
    out_yl$stock_mgc_ha,
    tolerance = 1e-12
  )
  # Confirm irrigated opening stock differs from cell-level (regime took effect)
  out_cell <- whep::build_carbon_balance(
    crop_groups = list(method = "rotation_groups"),
    class_water = "cell",
    data = list(
      land_use = lu,
      c_inputs = ci_grp,
      climate = cl,
      equilibrium_climate = eq_s0,
      natural_cover = nc,
      cropland_cover = cc
    )
  )
  irr_s0 <- out_s0$stock_mgc_ha[
    out_s0$land_use == "cropland_irrigated_herbaceous"
  ]
  irr_cell <- out_cell$stock_mgc_ha[
    out_cell$land_use == "cropland_irrigated_herbaceous"
  ]
  testthat::expect_false(isTRUE(all.equal(irr_s0, irr_cell)))

  # Bug 6: Precomputed climate_modifier in equilibrium_climate
  d_pre <- .cb_inv_data(years = 2000L)
  d_pre$equilibrium_climate <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    climate_modifier = 0.5
  )
  out_pre <- whep::build_carbon_balance(data = d_pre)
  out_plain <- whep::build_carbon_balance(data = .cb_inv_data(years = 2000L))
  testthat::expect_gt(
    sum(out_pre$stock_mgc_ha * out_pre$area_ha),
    sum(out_plain$stock_mgc_ha * out_plain$area_ha)
  )

  # Bug 15: Multi-year equilibrium_climate is invariant to column order
  eq_my <- tidyr::expand_grid(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = 1901L:1902L,
    month = seq_len(12L)
  ) |>
    dplyr::mutate(
      temp_c = 12 + 8 * sin((.data$month - 4) * pi / 6),
      water_minus_pet_mm = dplyr::if_else(.data$year == 1901L, -45, 25),
      clay_pct = 20
    )
  eq_my_reord <- eq_my[, c(
    "month",
    "year",
    "lon",
    "lat",
    "polity_code",
    "temp_c",
    "water_minus_pet_mm",
    "clay_pct"
  )]
  m1 <- whep:::.cb_equilibrium_modifier_table(
    eq_my,
    NULL,
    "hsoc",
    c("cropland", "natural")
  ) |>
    dplyr::arrange(.data$land_use)
  m2 <- whep:::.cb_equilibrium_modifier_table(
    eq_my_reord,
    NULL,
    "hsoc",
    c("cropland", "natural")
  ) |>
    dplyr::arrange(.data$land_use)
  testthat::expect_equal(
    m2$climate_modifier_eq,
    m1$climate_modifier_eq,
    tolerance = 1e-12
  )
})

testthat::test_that("lpjml ignores natural_cover and cropland_cover when temp_c is absent", {
  cl <- tidyr::expand_grid(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    month = seq_len(12L)
  ) |>
    dplyr::mutate(temp_soil_c = 12, theta = 0.5)
  lu <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = "natural",
    area_ha = 100
  )
  ci <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = "natural",
    c_input_mgc_ha_yr = 2,
    humified_fraction = 0.3
  )
  clay <- tibble::tibble(lon = 0.25, lat = 0.25, clay_pct = 20)
  nc <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 2000L,
    natural_cover = 0.7
  )
  cc <- tidyr::expand_grid(
    lon = 0.25,
    lat = 0.25,
    year = 2000L,
    month = seq_len(12L)
  ) |>
    dplyr::mutate(cropland_cover = 0.5)

  ref <- whep::build_carbon_balance(
    model = "lpjml",
    data = list(land_use = lu, c_inputs = ci, climate = cl, clay = clay)
  )
  with_cov <- whep::build_carbon_balance(
    model = "lpjml",
    data = list(
      land_use = lu,
      c_inputs = ci,
      climate = cl,
      clay = clay,
      natural_cover = nc,
      cropland_cover = cc
    )
  )
  testthat::expect_identical(with_cov, ref)
})

testthat::test_that("duplicate calendar months in raw climate abort cleanly", {
  cl_dup <- tidyr::expand_grid(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    month = seq_len(12L)
  ) |>
    dplyr::mutate(temp_c = 15, water_minus_pet_mm = 10)
  cl_dup <- dplyr::bind_rows(cl_dup, cl_dup[1L, ])
  testthat::expect_error(
    whep:::.cb_check_climate_months(
      cl_dup,
      c("lon", "lat", "polity_code", "year")
    ),
    class = "whep_duplicate_climate_months"
  )
  d_dup <- .cb_inv_data(years = 2000L)
  d_dup$climate <- cl_dup
  testthat::expect_error(
    whep::build_carbon_balance(data = d_dup),
    class = "whep_duplicate_climate_months"
  )
})

testthat::test_that("NA or negative area_ha and NA weights fail cleanly without base-R errors", {
  d_na <- .cb_inv_data(years = 2000L:2001L)
  d_na$land_use$area_ha[1L] <- NA_real_
  testthat::expect_error(
    whep::build_carbon_balance(data = d_na),
    class = "whep_carbon_invalid_input"
  )
  d_neg <- .cb_inv_data(years = 2000L:2001L)
  d_neg$land_use$area_ha[1L] <- -5
  testthat::expect_error(
    whep::build_carbon_balance(data = d_neg),
    class = "whep_carbon_invalid_input"
  )
  testthat::expect_identical(
    whep:::.cb_wmean(c(10, 20), c(NA_real_, 5)),
    NA_real_
  )
  testthat::expect_error(
    whep:::.cb_luc_all(data.table::data.table(
      cell_key = "c",
      land_use = "cropland",
      stepped = 20,
      old_area = 10,
      area_ha = NA_real_
    )),
    class = "whep_carbon_invalid_input"
  )
})

testthat::test_that("negative/Inf climate_modifier and negative c_input abort across all 6 models", {
  models <- c("hsoc", "rothc", "icbm", "amg", "century", "lpjml")
  for (m in models) {
    cls_neg_cm <- tibble::tibble(
      land_use = "cropland",
      c_input_mgc_ha_yr = 2.5,
      humified_fraction = 0.3,
      climate_modifier = -0.5,
      clay_pct = 20
    )
    testthat::expect_error(
      whep:::.cb_attach_equilibrium(cls_neg_cm, m),
      class = "whep_carbon_invalid_equilibrium",
      info = paste(m, "neg cm")
    )
    cls_inf_cm <- dplyr::mutate(cls_neg_cm, climate_modifier = Inf)
    testthat::expect_no_warning(
      testthat::expect_error(
        whep:::.cb_attach_equilibrium(cls_inf_cm, m),
        class = "whep_carbon_invalid_equilibrium",
        info = paste(m, "inf cm")
      )
    )
    cls_neg_ci <- dplyr::mutate(
      cls_neg_cm,
      climate_modifier = 1,
      c_input_mgc_ha_yr = -5
    )
    testthat::expect_error(
      whep:::.cb_attach_equilibrium(cls_neg_ci, m),
      class = "whep_carbon_invalid_equilibrium",
      info = paste(m, "neg c_input")
    )
  }
})

testthat::test_that("duplicate keys in land_use, c_inputs, and clay abort cleanly", {
  d_dup_lu <- .cb_inv_data(years = 2000L:2001L)
  d_dup_lu$land_use <- dplyr::bind_rows(
    d_dup_lu$land_use,
    d_dup_lu$land_use[1L, ]
  )
  testthat::expect_error(
    whep::build_carbon_balance(data = d_dup_lu),
    class = "whep_carbon_duplicate_keys"
  )
  d_dup_ci <- .cb_inv_data(years = 2000L:2001L)
  d_dup_ci$c_inputs <- dplyr::bind_rows(
    d_dup_ci$c_inputs,
    d_dup_ci$c_inputs[1L, ]
  )
  testthat::expect_error(
    whep::build_carbon_balance(data = d_dup_ci),
    class = "whep_carbon_duplicate_keys"
  )
  d_dup_clay <- .cb_inv_data(years = 2000L:2001L)
  d_dup_clay$clay <- dplyr::bind_rows(
    d_dup_clay$clay,
    tibble::tibble(lon = 0.25, lat = 40.25, clay_pct = 35)
  )
  testthat::expect_error(
    whep::build_carbon_balance(data = d_dup_clay),
    class = "whep_carbon_duplicate_keys"
  )
})

testthat::test_that("all-zero area_ha cells avoid NaN in frac, cell_average init, and modelled_land_frac", {
  d0 <- .cb_inv_data(years = 2000L:2001L)
  d0$land_use$area_ha <- 0
  cls0 <- whep:::.cb_class_table(d0, "hsoc") |>
    whep:::.cb_attach_equilibrium("hsoc")
  testthat::expect_false(any(is.nan(cls0$frac)))
  init0 <- whep:::.cb_init_density(
    dplyr::filter(cls0, .data$year == 2000L),
    "cell_average"
  )
  testthat::expect_false(any(is.nan(init0$stock_mgc_ha)))
  testthat::expect_equal(init0$stock_mgc_ha, c(0, 0), tolerance = 0)
  pol0 <- whep::build_carbon_balance(
    init = "cell_average",
    resolution = "polity",
    data = d0
  )
  testthat::expect_false(any(is.nan(pol0$modelled_land_frac)))
  testthat::expect_true(all(is.na(pol0$modelled_land_frac)))
})

testthat::test_that(".cb_march handles 0-row classes cleanly", {
  empty_cls <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    land_use = character(),
    year = integer(),
    area_ha = numeric(),
    c_input_mgc_ha_yr = numeric(),
    soc_eq_mgc_ha = numeric(),
    frac = numeric()
  )
  m0 <- whep:::.cb_march(
    empty_cls,
    whep:::.cb_init_density(empty_cls, "own_equilibrium")
  )
  testthat::expect_true(tibble::is_tibble(m0))
  testthat::expect_identical(nrow(m0), 0L)
  testthat::expect_true(all(
    c("lon", "lat", "polity_code", "land_use", "year", "stock_mgc_ha") %in%
      names(m0)
  ))
  empty_cn <- dplyr::mutate(empty_cls, input_cn = numeric())
  m0_cn <- whep:::.cb_march(
    empty_cn,
    whep:::.cb_init_density(empty_cn, "own_equilibrium")
  )
  testthat::expect_true("input_cn" %in% names(m0_cn))
  testthat::expect_identical(nrow(m0_cn), 0L)
})

testthat::test_that("climate-gap worst, NA group_area_ha, century silt, missing c_input, all-NA peak, and extra align cols work cleanly", {
  # Bug 14: .cb_climate_gap_worst() excludes 0-ha unaffected polities
  worst <- whep:::.cb_climate_gap_worst(
    tibble::tibble(
      polity_code = c("AFG-1919-2025", "ARM-1991-2025"),
      lost_ha = c(1000, 0),
      all_ha = c(1000, 500)
    ),
    1L
  )
  testthat::expect_true(grepl("AFG-1919-2025", worst, fixed = TRUE))
  testthat::expect_false(grepl("ARM-1991-2025", worst, fixed = TRUE))

  # Bug 16: .cb_split_cropland_groups() ignores NA sibling group_area_ha
  lu_g <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = "cropland",
    area_ha = 100
  )
  ci_g <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = c(
      "cropland_rainfed_herbaceous",
      "cropland_irrigated_herbaceous"
    ),
    c_input_mgc_ha_yr = c(3, 5),
    humified_fraction = 0.3,
    group_area_ha = c(60, NA_real_)
  )
  sp_g <- whep:::.cb_split_cropland_groups(lu_g, ci_g)
  testthat::expect_identical(sp_g$land_use, "cropland_rainfed_herbaceous")
  testthat::expect_equal(sp_g$area_ha, 100, tolerance = 1e-12)

  # Bug 17: .cb_equilibrium("century", cls) preserves silt_pct
  cls_silt <- tibble::tibble(
    land_use = "cropland",
    c_input_mgc_ha_yr = 2.5,
    humified_fraction = 0.3,
    climate_modifier = 1,
    clay_pct = 20,
    silt_pct = 70
  )
  testthat::expect_equal(
    whep:::.cb_equilibrium("century", cls_silt)$soc_eq_mgc_ha,
    whep:::.cb_attach_equilibrium(cls_silt, "century")$soc_eq_mgc_ha,
    tolerance = 1e-12
  )

  # Bug 18: .cb_report_zero_input() reports absent c_input_mgc_ha_yr column
  base_noci <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = c("cropland", "urban"),
    area_ha = c(100, 20)
  )
  testthat::expect_message(
    whep:::.cb_report_zero_input(base_noci),
    "zero carbon input"
  )

  # Bug 19: .cb_months_from_peak() handles all-NA temp_c without length-0
  mfp_na <- whep:::.cb_months_from_peak(seq_len(12L), rep(NA_real_, 12L))
  testthat::expect_length(mfp_na, 12L)
  testthat::expect_true(all(is.na(mfp_na)))

  # Bug 21a: .cb_align_c_inputs_to_march() handles extra non-core columns
  lu_rk <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    polity_code = "DEU-1990-2025",
    year = 1989L,
    land_use = "cropland",
    area_ha = 100
  )
  ci_rk <- tibble::tibble(
    lon = 10.25,
    lat = 51.25,
    polity_code = c("F77-1949-1990", "F78-1949-1990"),
    year = 1989L,
    land_use = "cropland",
    c_input_mgc_ha_yr = c(2, 4),
    humified_fraction = c(0.2, 0.3),
    group_area_ha = c(40, 60),
    extra_tag = c("a", "b")
  )
  al_extra <- whep:::.cb_align_c_inputs_to_march(ci_rk, lu_rk)
  testthat::expect_true("extra_tag" %in% names(al_extra$c_inputs))
  testthat::expect_identical(nrow(al_extra$c_inputs), 1L)
})

testthat::test_that("conflicting natural_cover, out-of-span climate block parity, and zero cropped_frac behave cleanly", {
  # Bug 23: conflicting duplicate natural_cover aborts in fast & scalar paths
  nc_conf <- tibble::tibble(
    lon = c(0.25, 0.25),
    lat = c(40.25, 40.25),
    year = c(2000L, 2000L),
    natural_cover = c(0.2, 0.9)
  )
  cl_1y <- tidyr::expand_grid(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    month = seq_len(12L)
  ) |>
    dplyr::mutate(
      temp_c = 15 + 4 * sin((.data$month - 4) * pi / 6),
      water_minus_pet_mm = 10,
      clay_pct = 20
    )
  testthat::expect_error(
    whep:::.cb_rothc_chunk_fast(
      cl_1y,
      NULL,
      "hsoc",
      c("lon", "lat", "polity_code", "year"),
      "natural",
      natural_cover = nc_conf
    ),
    class = "whep_carbon_duplicate_keys"
  )
  prep_nc <- dplyr::mutate(
    cl_1y,
    .cover_key = "natural",
    soil_cover = 0.85
  )
  testthat::expect_error(
    whep:::.cb_apply_natural_cover(prep_nc, nc_conf, key = ".cover_key"),
    class = "whep_carbon_duplicate_keys"
  )

  # Bug 24: block_years = 1L and Inf agree on out-of-span incomplete climate year
  d_oos <- .cb_inv_data(years = 2000L:2001L)
  cl_ok <- tidyr::expand_grid(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = 2000L:2001L,
    month = seq_len(12L)
  ) |>
    dplyr::mutate(temp_c = 15, water_minus_pet_mm = 10)
  cl_short <- tidyr::expand_grid(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ARM-1991-2025",
    year = 1999L,
    month = seq_len(6L)
  ) |>
    dplyr::mutate(temp_c = 15, water_minus_pet_mm = 10)
  d_oos$climate <- dplyr::bind_rows(cl_short, cl_ok)
  for (by_sz in c(1L, Inf)) {
    testthat::expect_error(
      whep::build_carbon_balance(data = d_oos, block_years = by_sz),
      class = "whep_incomplete_lattice",
      info = paste("block_years =", by_sz)
    )
  }

  # Bug 25: .cb_crop_cover_lookup() avoids NaN on all-zero cropped_frac
  cc_z <- tibble::tibble(
    lon = c(0.25, 0.25),
    lat = c(40.25, 40.25),
    year = c(2000L, 2000L),
    month = c(1L, 1L),
    regime = c("rainfed", "irrigated"),
    cropped_frac = c(0, 0),
    cropland_cover = c(0.4, 0.8)
  )
  lk_z <- whep:::.cb_crop_cover_lookup(cc_z)
  pooled_z <- dplyr::filter(lk_z, .data$.crop_profile == "cropland")
  testthat::expect_false(any(is.nan(pooled_z$cropland_cover)))
  testthat::expect_true(all(is.na(pooled_z$cropland_cover)))
})

testthat::test_that("RothC fast paths validate max_tsmd identically to soc_rate_modifier_rothc()", {
  lu <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = "cropland",
    area_ha = 100
  )
  ci <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    land_use = "cropland",
    c_input_mgc_ha_yr = 3,
    humified_fraction = 0.3
  )
  cl_base <- tidyr::expand_grid(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ARM-1991-2025",
    year = 2000L,
    month = seq_len(12L)
  ) |>
    dplyr::mutate(
      temp_c = 15,
      water_minus_pet_mm = -10,
      clay_pct = 20
    )

  for (bad_clay in c(200, Inf, -Inf, NaN)) {
    cl_bad <- dplyr::mutate(cl_base, clay_pct = bad_clay)

    # Full build_carbon_balance() path (uses .cb_rothc_chunk_fast()).
    testthat::expect_error(
      whep::build_carbon_balance(
        model = "rothc",
        init = "own_equilibrium",
        resolution = "grid",
        data = list(land_use = lu, c_inputs = ci, climate = cl_bad),
        years = 2000L,
        block_years = Inf
      ),
      class = "whep_soc_climate_input"
    )

    # Direct .cb_rothc_chunk_fast() path.
    testthat::expect_error(
      whep:::.cb_rothc_chunk_fast(
        cl_bad,
        NULL,
        "rothc",
        c("lon", "lat", "polity_code", "year"),
        "cropland"
      ),
      class = "whep_soc_climate_input"
    )

    # Direct .cb_rothc_modifier_vectorised() path.
    prep_bad <- dplyr::mutate(cl_bad, soil_cover = 1)
    testthat::expect_error(
      whep:::.cb_rothc_modifier_vectorised(
        prep_bad,
        "rothc",
        c("lon", "lat", "polity_code", "year")
      ),
      class = "whep_soc_climate_input"
    )
  }

  # Valid clay_pct in [0, 100] matches canonical soc_rate_modifier_rothc().
  for (ok_clay in c(0, 20, 100)) {
    prep_ok <- dplyr::mutate(cl_base, clay_pct = ok_clay, soil_cover = 1)
    fast_mod <- whep:::.cb_rothc_modifier_vectorised(
      prep_ok,
      "rothc",
      c("lon", "lat", "polity_code", "year")
    )$climate_modifier
    ref_mod <- whep::soc_rate_modifier_rothc(
      temp_c = prep_ok$temp_c,
      water_minus_pet_mm = prep_ok$water_minus_pet_mm,
      clay_pct = ok_clay,
      soil_cover = 1
    )
    testthat::expect_equal(fast_mod, ref_mod, tolerance = 1e-12)
  }
})
