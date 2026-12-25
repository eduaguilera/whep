# build_regime_yield_ratio() and split_regime_yield(): the irrigated:rainfed
# yield ratio of issue #1233 and the conservation split. Fully
# offline: every input is a hand-built fixture passed through `data` or
# `production`. Nothing here reaches a pin, a WHEP_* path or the network.
#
# Area codes are WHEP polity buckets: Spain 203, France 68, Italy 106, USA 231.

# SPAM2010 country totals, as read_spam_yields() rows (one row per country,
# crop and technology is enough: the engine sums over pixels anyway).
.ryr_spam_fixture <- function() {
  tibble::tribble(
    ~iso3, ~spam_crop, ~technology, ~harvested_area_ha, ~production_t,
    # Wheat: Spain 5 vs 3 t/ha; France rainfed only.
    "ESP", "whea", "I", 100, 500,
    "ESP", "whea", "R", 400, 1200,
    "FRA", "whea", "I", 0, 0,
    "FRA", "whea", "R", 500, 3500,
    # Barley: Spain 2 vs 1 t/ha.
    "ESP", "barl", "I", 50, 100,
    "ESP", "barl", "R", 150, 150,
    # Other cereals: Spain rainfed only, so undefined there.
    "ESP", "ocer", "R", 20, 20,
    # A pixel whose ISO3 maps to no WHEP polity still counts globally.
    "ZZZ", "ocer", "I", 10, 40,
    "ZZZ", "ocer", "R", 10, 20,
    # Millet, pooled over pearl and small millet.
    "ESP", "pmil", "I", 10, 20,
    "ESP", "pmil", "R", 10, 10,
    "ESP", "smil", "I", 30, 120,
    "ESP", "smil", "R", 90, 90,
    # Rice below 1 in Spain: the anchor floor.
    "ESP", "rice", "I", 10, 10,
    "ESP", "rice", "R", 10, 20,
    # Maize 6 vs 1: large enough for the level cap.
    "ESP", "maiz", "I", 10, 60,
    "ESP", "maiz", "R", 10, 10,
    # Oil crops and fibres for Linum and Hemp.
    "ESP", "ooil", "I", 10, 30,
    "ESP", "ooil", "R", 10, 10,
    "FRA", "ofib", "I", 20, 40,
    "FRA", "ofib", "R", 20, 20
  )
}

# The faostat-fertilizer-nutrients pin shape (agricultural use of N).
.ryr_fert_fixture <- function() {
  tibble::tribble(
    ~`Area Code`, ~Year, ~Value,
    203L, 1961L, 156,
    203L, 1962L, 156,
    203L, 1963L, 156,
    203L, 1964L, 156,
    203L, 1965L, 156,
    203L, 2000L, 2000,
    203L, 2010L, 1000,
    68L, 2000L, 500,
    68L, 2010L, 0,
    231L, 2010L, 5000,
    # The USSR (228) reports 1961-1965; its successors Russia (185) and
    # Ukraine (230) report in 2010.
    228L, 1961L, 1000,
    228L, 1962L, 1000,
    228L, 1963L, 1000,
    228L, 1964L, 1000,
    228L, 1965L, 1000,
    185L, 2010L, 300,
    230L, 2010L, 100
  ) |>
    dplyr::mutate(
      Element = "Agricultural Use",
      Item = "Nutrient nitrogen N (total)"
    )
}

.ryr_cropland_fixture <- function() {
  tibble::tribble(
    ~polity_code,     ~year, ~cropland_ha,
    "ESP-1800-2025",  1950L, 1000,
    "ESP-1800-2025",  1990L, 1000,
    "ESP-1800-2025",  2000L, 1000,
    "ESP-1800-2025",  2010L, 1000,
    "FRA-1919-2025",  2000L, 1000,
    "FRA-1919-2025",  2010L, 1000,
    "ITA-1947-2025",  2010L, 1000,
    "USA-1959-2025",  2010L, 1000,
    # The USSR has FAOSTAT cropland from 1961 only; before, it takes its
    # successors' LUH2 back-cast (see .ryr_luh2_fixture()).
    "F228-1945-1991", 1961L, 1000,
    "RUS-1991-2014",  2010L, 1000,
    "UKR-1991-2014",  2010L, 1000
  )
}

# The raw `faostat-production` pin shape, read for the Linum and Hemp
# dominance: flax fibre is 771 "Flax, raw or retted" there.
.ryr_production_fixture <- function() {
  tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element, ~Year, ~Value,
    # Linum: Spain seed-dominant, France fibre-dominant, Italy neither.
    203L, 333L, "Production", 2010L, 100,
    203L, 771L, "Production", 2010L, 10,
    68L, 333L, "Production", 2010L, 5,
    68L, 771L, "Production", 2010L, 50,
    # Another element never counts.
    68L, 333L, "Area harvested", 2010L, 1e6,
    # Hemp: Spain fibre only, and Spain has no SPAM `ofib`.
    203L, 777L, "Production", 2010L, 3,
    # Outside 1961-2023: ignored.
    106L, 771L, "Production", 1950L, 1e6
  )
}

# LUH2 national cropland (Mha) of the USSR's successors: 15 in 1950 and 25 in
# 1961, so the USSR's 1950 cropland is 1,000 ha x 15 / 25 = 600 ha.
.ryr_luh2_fixture <- function() {
  tibble::tribble(
    ~ISO3, ~Year, ~Land_Use, ~Area_Mha,
    "RUS", 1950L, "c3ann", 10,
    "RUS", 1961L, "c3ann", 20,
    "UKR", 1950L, "c3ann", 5,
    "UKR", 1961L, "c3ann", 5
  )
}

# The cells the LPJmL run covers: Italy's cell is off its land mask.
.ryr_grid_fixture <- function() {
  tibble::tibble(
    lon = c(-3.25, -3.75, 2.25, 37.25),
    lat = c(40.25, 40.25, 46.25, 55.75)
  )
}

.ryr_lpjml_row <- function(lon, lat, year, crop, y_r, y_i, f_r, f_i) {
  tibble::tibble(
    lon = lon,
    lat = lat,
    year = as.integer(year),
    lpjml_crop = crop,
    yield_rainfed = y_r,
    yield_irrigated = y_i,
    stand_frac_rainfed = f_r,
    stand_frac_irrigated = f_i,
    method_regime_yield = dplyr::if_else(
      year < 1901L,
      "lpjml_band_harvest_recycled_climate",
      "lpjml_band_harvest"
    )
  )
}

# Spain's cells are (-3.25, 40.25) and (-3.75, 40.25); France (2.25, 46.25);
# Italy (12.25, 42.25).
.ryr_lpjml_fixture <- function() {
  dplyr::bind_rows(
    .ryr_lpjml_row(-3.25, 40.25, 2010, "temperate cereals", 100, 300, .1, .1),
    .ryr_lpjml_row(-3.25, 40.25, 2000, "temperate cereals", 100, 50, .1, .1),
    .ryr_lpjml_row(-3.25, 40.25, 1950, "temperate cereals", 100, 200, .1, .1),
    .ryr_lpjml_row(-3.25, 40.25, 1900, "temperate cereals", 100, 200, .1, .1),
    .ryr_lpjml_row(-3.25, 40.25, 2000, "maize", 100, 200, .1, .1),
    # A bad maize year: 16 against the cell's own 4 (temporal 4).
    .ryr_lpjml_row(-3.25, 40.25, 2010, "maize", 100, 1600, .1, .1),
    # Pulses have a cell-year ratio but no 1994-2023 rows at all.
    .ryr_lpjml_row(-3.25, 40.25, 2010, "pulses", 100, 130, .1, .1),
    .ryr_lpjml_row(-3.25, 40.25, 2010, "others", 100, 150, .1, .1),
    .ryr_lpjml_row(2.25, 46.25, 2010, "temperate cereals", 100, 100, .1, .1)
  )
}

# The normaliser years: Spain's temperate cereals 2 over the window, others
# 1.5. Maize is 4 in the first Spanish cell and 1 in the second, so Spain's
# maize is (400 + 100) / 2 / 100 = 2.5 and the first cell's spatial part is
# 4 / 2.5 = 1.6 (both cells lie on one latitude, so their areas are equal).
.ryr_window_fixture <- function() {
  dplyr::bind_rows(
    .ryr_lpjml_row(-3.25, 40.25, 2000, "temperate cereals", 100, 200, .1, .1),
    .ryr_lpjml_row(-3.25, 40.25, 2001, "others", 100, 150, .1, .1),
    .ryr_lpjml_row(-3.25, 40.25, 2000, "maize", 100, 400, .1, .1),
    .ryr_lpjml_row(-3.75, 40.25, 2001, "maize", 100, 100, .1, .1),
    .ryr_lpjml_row(2.25, 46.25, 2000, "temperate cereals", 100, 100, .1, .1),
    # Outside 1994-2023: never enters the normaliser.
    .ryr_lpjml_row(-3.25, 40.25, 1980, "temperate cereals", 100, 900, .1, .1)
  )
}

.ryr_data <- function() {
  list(
    spam = .ryr_spam_fixture(),
    fertilizer = .ryr_fert_fixture(),
    cropland = .ryr_cropland_fixture(),
    luh2 = .ryr_luh2_fixture(),
    faostat_production = .ryr_production_fixture(),
    lpjml = .ryr_lpjml_fixture(),
    lpjml_window = .ryr_window_fixture(),
    lpjml_grid = .ryr_grid_fixture()
  )
}

.ryr_cell <- function(area_code, item, year) {
  coords <- list(
    `203` = c(-3.25, 40.25),
    `68` = c(2.25, 46.25),
    `106` = c(12.25, 42.25),
    `185` = c(37.25, 55.75),
    `228` = c(37.25, 55.75)
  )[[as.character(area_code)]]
  pol <- c(
    `203` = "ESP-1800-2025",
    `68` = "FRA-1919-2025",
    `106` = "ITA-1947-2025",
    `185` = "RUS-1991-2014",
    `228` = "F228-1945-1991"
  )[[as.character(area_code)]]
  tibble::tibble(
    lon = coords[[1]],
    lat = coords[[2]],
    polity_code = pol,
    item_prod_code = as.integer(item),
    year = as.integer(year)
  )
}

# Many tests build the same cells against the same fixture (#1349). A build is
# a pure function of `cells` here, since `data` is always `.ryr_data()` and
# nothing in this file mocks a binding, so each distinct `cells` is built once
# per file and the result shared. The data itself is shared too. The last test
# asserts nothing changed either.
.ryr_build <- function(cells) {
  memo_fixture(
    paste0("ryr_build_", rlang::hash(cells)),
    \() whep::build_regime_yield_ratio(cells, data = .ryr_shared_data())
  )
}

.ryr_shared_data <- function() {
  memo_fixture("ryr_data", .ryr_data)
}

.ryr_one <- function(area_code, item, year) {
  .ryr_build(.ryr_cell(area_code, item, year))
}

# -- Anchor -------------------------------------------------------------------

testthat::test_that("the anchor is the ratio of the country's summed yields", {
  out <- .ryr_one(203, 15, 2010)
  testthat::expect_equal(out$ratio_spam, (500 / 100) / (1200 / 400))
  testthat::expect_identical(out$method_ratio_anchor, "spam_country")
  testthat::expect_identical(out$spam_crop_used, "whea")
})

testthat::test_that("a country without the crop's ratio takes the global one", {
  out <- .ryr_one(68, 15, 2010)
  global <- (500 / 100) / ((1200 + 3500) / (400 + 500))
  testthat::expect_equal(out$ratio_spam, global)
  testthat::expect_identical(out$method_ratio_anchor, "spam_global")
})

testthat::test_that("`+` on a direct row pools the crops before the ratio", {
  out <- .ryr_one(203, 79, 2010)
  pooled <- ((20 + 120) / (10 + 30)) / ((10 + 90) / (10 + 90))
  testthat::expect_equal(out$ratio_spam, pooled)
  # Not the mean of the two crops' ratios (2 and 4).
  testthat::expect_false(isTRUE(all.equal(out$ratio_spam, 3)))
})

testthat::test_that("a composite drops undefined members and renormalises", {
  # Spain's other cereals are rainfed only, so only wheat (area 500)
  # and barley (area 200) weigh.
  out <- .ryr_one(203, 638, 2010)
  expected <- (500 * (5 / 3) + 200 * 2) / 700
  testthat::expect_equal(out$ratio_spam, expected)
  testthat::expect_identical(out$method_ratio_anchor, "spam_composite_country")
})

testthat::test_that("a composite with no defined member is the global one", {
  # France has no irrigated wheat, barley or other cereals. Global: wheat
  # 5 / (4700 / 900), weight 1000; barley 2, weight 200; other cereals
  # 4 / (40 / 30), weight 40.
  out <- .ryr_one(68, 638, 2010)
  r_w <- 5 / (4700 / 900)
  r_o <- 4 / (40 / 30)
  expected <- (1000 * r_w + 200 * 2 + 40 * r_o) / 1240
  testthat::expect_equal(out$ratio_spam, expected)
  testthat::expect_identical(out$method_ratio_anchor, "spam_composite_global")
})

testthat::test_that("Linum takes the dominant product's SPAM aggregate", {
  cells <- dplyr::bind_rows(
    .ryr_cell(203, 772, 2010),
    .ryr_cell(68, 772, 2010),
    .ryr_cell(106, 772, 2010)
  )
  out <- .ryr_build(cells) |>
    dplyr::arrange(factor(
      .data$polity_code,
      levels = c("FRA-1919-2025", "ITA-1947-2025", "ESP-1800-2025")
    ))
  # France 68: flax fibre dominates -> ofib, France's own ratio 2.
  # Italy 106: produced neither -> the world's dominant product, linseed
  # (105 t vs 60 t), with its global ratio 3.
  # Spain 203: linseed dominates -> ooil, Spain's own ratio 3.
  testthat::expect_identical(out$spam_crop_used, c("ofib", "ooil", "ooil"))
  testthat::expect_equal(out$ratio_spam, c(2, 3, 3))
  testthat::expect_identical(
    out$method_ratio_anchor,
    c(
      "spam_dominance_country",
      "spam_dominance_world",
      "spam_dominance_country"
    )
  )
  testthat::expect_identical(
    out$method_dominance,
    rep("dominance_raw_faostat", 3)
  )
  wheat <- .ryr_one(203, 15, 2010)
  testthat::expect_identical(wheat$method_dominance, "not_applicable")
})

testthat::test_that("a dominant product SPAM lacks in the country is global", {
  # Spain's hemp is fibre only, and Spain has no SPAM `ofib`.
  out <- .ryr_one(203, 776, 2010)
  testthat::expect_identical(out$spam_crop_used, "ofib")
  testthat::expect_equal(out$ratio_spam, 2)
  testthat::expect_identical(out$method_ratio_anchor, "spam_dominance_global")
})

testthat::test_that("a crop SPAM has nowhere gets no ratio", {
  out <- .ryr_one(203, 249, 2010)
  testthat::expect_identical(out$method_ratio_anchor, "spam_none")
  testthat::expect_true(is.na(out$ratio_unbounded))
})

testthat::test_that("an anchor below 1 is floored and stamped", {
  out <- .ryr_one(203, 27, 2010)
  testthat::expect_equal(out$ratio_spam, 0.5)
  testthat::expect_identical(out$ratio_anchor, 1)
  testthat::expect_match(out$method_regime_yield, "anchor_floor")
})

# -- Level --------------------------------------------------------------------

testthat::test_that("the level scales the excess gap with N per hectare", {
  # Spain: 2 kg/ha in 2000 against 1 in 2010.
  out <- .ryr_one(203, 15, 2000)
  testthat::expect_equal(out$ratio_level, 1 + (5 / 3 - 1) * 2)
  testthat::expect_identical(out$method_ratio_trend, "faostat")
  at_2010 <- .ryr_one(203, 15, 2010)
  testthat::expect_equal(at_2010$ratio_level, at_2010$ratio_anchor)
})

# Both Spanish cells, so Spain's maize normal pools them.
.ryr_spain_maize <- function(year) {
  dplyr::bind_rows(
    .ryr_cell(203, 56, year),
    tibble::tibble(
      lon = -3.75,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      item_prod_code = 56L,
      year = as.integer(year)
    )
  ) |>
    .ryr_build() |>
    dplyr::arrange(dplyr::desc(.data$lon))
}

testthat::test_that("the anomalies scale the excess, capped at 9 long-term", {
  # Maize in 2000: anchor 6, scale 2 -> level 11 (uncapped); its excess 10 x
  # spatial 1.6 = 16, capped to 9 -> long-term 10; a good year (temporal 0.5)
  # halves the excess: R = 1 + 9 x 0.5 = 5.5.
  out <- .ryr_spain_maize(2000)[1, ]
  testthat::expect_equal(out$ratio_level, 11)
  testthat::expect_equal(out$ratio_spatial, 1.6)
  testthat::expect_identical(out$ratio_long_term, 10)
  testthat::expect_equal(out$ratio_temporal, 0.5)
  testthat::expect_equal(out$ratio_unbounded, 5.5)
  testthat::expect_match(out$method_regime_yield, "level_cap")
  # The second cell: 10 x spatial 0.4 = 4, under the cap: long-term 5.
  dry <- .ryr_spain_maize(2000)[2, ]
  testthat::expect_equal(dry$ratio_spatial, 0.4)
  testthat::expect_equal(dry$ratio_long_term, 5)
  testthat::expect_identical(dry$method_ratio_temporal, "no_cell_ratio")
  testthat::expect_identical(dry$method_regime_yield, "none")
})

testthat::test_that("only the temporal part takes R past 10", {
  # Maize in 2010: level 6, excess 5 x spatial 1.6 = 8 (under the cap), so
  # long-term 9; the bad year (temporal 16 / 4 = 4) lifts R to 1 + 8 x 4.
  out <- .ryr_spain_maize(2010)[1, ]
  testthat::expect_equal(out$ratio_long_term, 9)
  testthat::expect_equal(out$ratio_temporal, 4)
  testthat::expect_equal(out$ratio_unbounded, 33)
  testthat::expect_gt(out$ratio_unbounded, 10)
  testthat::expect_identical(out$method_regime_yield, "none")
})

testthat::test_that("R is 1 wherever the level is 1, whatever the anomaly", {
  x <- tibble::tibble(
    lon = 0,
    lat = 0,
    polity_code = "ARM-1991-2025",
    item_prod_code = 1L,
    year = 2000L,
    ratio_spam = c(3, 3, 0.5),
    n_scale = c(0, 0, 1),
    ratio_spatial = c(2, 0.3, 5),
    ratio_temporal = c(5, 0.1, 7),
    spam_crop_used = "whea",
    method_ratio_anchor = "spam_country",
    method_ratio_trend = "faostat",
    method_ratio_n_2010 = "own",
    method_ratio_cropland = "own",
    method_dominance = "not_applicable",
    method_ratio_spatial = "lpjml",
    method_ratio_temporal = "lpjml"
  )
  out <- whep:::.ryr_combine(x)
  testthat::expect_identical(out$ratio_level, c(1, 1, 1))
  testthat::expect_identical(out$ratio_unbounded, c(1, 1, 1))
})

testthat::test_that("no synthetic N in 2010 keeps the level at 1", {
  out <- .ryr_one(68, 15, 2000)
  testthat::expect_identical(out$method_ratio_trend, "n_2010_zero")
  testthat::expect_identical(out$ratio_level, 1)
})

testthat::test_that("before 1913 there is no synthetic N and no gap", {
  out <- .ryr_one(203, 15, 1900)
  testthat::expect_identical(out$method_ratio_trend, "pre_synthetic_n")
  testthat::expect_identical(out$ratio_level, 1)
})

testthat::test_that("1913-1960 uses the Smil back-cast", {
  # Spain's 1961-1965 mean (156 t) over Smil's interpolated 1961-1965 mean
  # (15,600 kt) is a share of 1e-5; Smil 1950 is 3,700 kt, so 37 t on
  # 1,000 ha against 1 t/ha in 2010.
  out <- .ryr_one(203, 15, 1950)
  testthat::expect_identical(out$method_ratio_trend, "smil_backcast")
  testthat::expect_equal(out$ratio_level, 1 + (5 / 3 - 1) * 0.037)
})

testthat::test_that("a missing N value gives no ratio rather than a guess", {
  no_t <- .ryr_one(203, 15, 1990)
  testthat::expect_identical(no_t$method_ratio_trend, "no_n_t")
  testthat::expect_true(is.na(no_t$ratio_unbounded))
  no_2010 <- .ryr_one(106, 15, 2010)
  testthat::expect_identical(no_2010$method_ratio_trend, "no_n_2010")
  testthat::expect_true(is.na(no_2010$ratio_unbounded))
})

# -- Anomaly ------------------------------------------------------------------

testthat::test_that("spatial x temporal is the cell-year over country ratio", {
  # Spain's cereal cell: 3 in 2010, its window ratio 2 and Spain's 2 (the 1980
  # row is outside the window and does not count): spatial 1, temporal 1.5.
  out <- .ryr_one(203, 15, 2010)
  testthat::expect_equal(out$ratio_spatial, 1)
  testthat::expect_equal(out$ratio_temporal, 1.5)
  testthat::expect_equal(out$ratio_anomaly, 1.5)
  testthat::expect_identical(out$method_ratio_spatial, "lpjml")
  testthat::expect_identical(out$method_ratio_temporal, "lpjml")
  testthat::expect_equal(
    out$ratio_unbounded,
    1 + (out$ratio_long_term - 1) * 1.5
  )
  # Maize: 16 in the cell in 2010 over Spain's 2.5 = 6.4 = 1.6 x 4.
  maize <- .ryr_spain_maize(2010)[1, ]
  testthat::expect_equal(maize$ratio_anomaly, 16 / 2.5)
  testthat::expect_equal(
    maize$ratio_spatial * maize$ratio_temporal,
    maize$ratio_anomaly
  )
})

testthat::test_that("items on the others stand use its anomaly", {
  out <- .ryr_one(203, 772, 2010)
  testthat::expect_equal(out$ratio_anomaly, 1)
  testthat::expect_identical(out$method_ratio_temporal, "lpjml")
})

testthat::test_that("an undefined LPJmL ratio leaves its part at 1", {
  no_cell <- .ryr_one(203, 27, 2010)
  testthat::expect_identical(no_cell$method_ratio_temporal, "no_cell_ratio")
  testthat::expect_identical(no_cell$method_ratio_spatial, "no_cell_normal")
  testthat::expect_identical(no_cell$ratio_anomaly, 1)
  # Beans (pulses): a 2010 ratio but no 1994-2023 one, so both parts are 1.
  no_normal <- .ryr_one(203, 176, 2010)
  testthat::expect_identical(no_normal$method_ratio_temporal, "no_cell_normal")
  testthat::expect_identical(no_normal$method_ratio_spatial, "no_cell_normal")
  testthat::expect_identical(no_normal$ratio_temporal, 1)
  testthat::expect_identical(no_normal$ratio_spatial, 1)
})

testthat::test_that("years before 1901 are stamped as recycled climate", {
  out <- .ryr_one(203, 15, 1900)
  testthat::expect_identical(
    out$method_ratio_temporal,
    "lpjml_recycled_climate"
  )
  testthat::expect_equal(out$ratio_anomaly, 1)
})

testthat::test_that("a good year shrinks the excess towards 1, never below", {
  # Spain 2000: level 1 + (2/3) * 2, temporal 0.5 / 2 = 0.25.
  out <- .ryr_one(203, 15, 2000)
  testthat::expect_equal(out$ratio_temporal, 0.25)
  testthat::expect_equal(
    out$ratio_unbounded,
    1 + (out$ratio_long_term - 1) * 0.25
  )
  testthat::expect_gt(out$ratio_unbounded, 1)
})

testthat::test_that("a cell the LPJmL run does not cover keeps anomaly 1", {
  out <- .ryr_one(106, 15, 2010)
  testthat::expect_identical(out$method_ratio_spatial, "no_lpjml_cell")
  testthat::expect_identical(out$method_ratio_temporal, "no_lpjml_cell")
  testthat::expect_identical(out$ratio_anomaly, 1)
})

# -- Synthetic N through the polity lineage -----------------------------------

testthat::test_that("a successor takes its predecessor's N before it existed", {
  # Russia (185) reports no N in 1961; the USSR's 1,000 t on 1,000 ha is
  # 1 t/ha, against Russia's own 0.3 t/ha in 2010.
  # Maize has no SPAM ratio in Russia; the global one is Spain's 6.
  out <- .ryr_one(185, 56, 1961)
  testthat::expect_identical(out$method_ratio_trend, "faostat_predecessor")
  testthat::expect_identical(out$method_ratio_n_2010, "own")
  testthat::expect_equal(out$ratio_level, 1 + (6 - 1) * (1 / 0.3))
  smil <- .ryr_one(185, 56, 1950)
  testthat::expect_identical(
    smil$method_ratio_trend,
    "smil_backcast_predecessor"
  )
  testthat::expect_identical(
    smil$method_ratio_cropland,
    "successors_luh2_backcast"
  )
})

testthat::test_that("before 1961 the USSR divides by its successors' land", {
  # The USSR's 1950 N: Smil 1950 (3,700 kt) x its 1961-1965 share (1,000 t
  # over Smil's 15,600 kt); its cropland: 1,000 ha x 15 / 25 = 600 ha; its
  # 2010 N: its successors' 0.2 t/ha.
  out <- .ryr_one(228, 56, 1950)
  n_1950 <- 3700 * 1000 / 15600
  testthat::expect_identical(out$method_ratio_trend, "smil_backcast")
  testthat::expect_identical(
    out$method_ratio_cropland,
    "successors_luh2_backcast"
  )
  testthat::expect_identical(out$method_ratio_n_2010, "successors")
  testthat::expect_equal(out$ratio_level, 1 + (6 - 1) * (n_1950 / 600) / 0.2)
})

testthat::test_that("before 1961 a territory with no N reported has level 1", {
  # France reported no N in 1961-1965 and nothing reported for it.
  out <- .ryr_one(68, 15, 1950)
  testthat::expect_identical(out$method_ratio_trend, "no_n_reported_pre1961")
  testthat::expect_identical(out$ratio_level, 1)
  testthat::expect_identical(out$ratio_unbounded, 1)
  # From 1961 a missing value is a gap, not a zero.
  testthat::expect_true(is.na(.ryr_one(203, 15, 1990)$ratio_unbounded))
})

testthat::test_that("a historical polity takes its successors' 2010 N", {
  # The USSR has no 2010 value; Russia and Ukraine together have 400 t on
  # 2,000 ha, 0.2 t/ha, against the USSR's own 1 t/ha in 1961.
  out <- .ryr_one(228, 56, 1961)
  testthat::expect_identical(out$method_ratio_trend, "faostat")
  testthat::expect_identical(out$method_ratio_n_2010, "successors")
  testthat::expect_equal(out$ratio_level, 1 + (6 - 1) * 5)
})

testthat::test_that("the normaliser is a ratio of area-weighted sums", {
  window <- dplyr::bind_rows(
    .ryr_lpjml_row(10.25, 45.25, 2000, "maize", 100, 200, .1, .1),
    .ryr_lpjml_row(10.75, 45.25, 2000, "maize", 100, 600, .1, .3)
  )
  cell_map <- tibble::tibble(
    lon = c(10.25, 10.75),
    lat = 45.25,
    polity_code = "ITA-1947-2025"
  )
  out <- whep:::.ryr_lpjml_normal(cell_map, whep:::.ryr_window_sums(window))
  # Irrigated (0.1 * 200 + 0.3 * 600) / 0.4 = 500 over rainfed 100: 5, not
  # the mean of the cell ratios (2 and 6).
  testthat::expect_equal(out$lpjml_normal, 5)
})

# -- Invariants over a full fixture run ---------------------------------------

.ryr_all_cells <- function() {
  tidyr::expand_grid(
    polity_code = c("ESP-1800-2025", "FRA-1919-2025", "ITA-1947-2025"),
    item_prod_code = c(15L, 27L, 56L, 79L, 176L, 249L, 638L, 772L, 776L),
    year = c(1900L, 1950L, 1990L, 2000L, 2010L)
  ) |>
    dplyr::mutate(
      lon = c(
        `ESP-1800-2025` = -3.25,
        `FRA-1919-2025` = 2.25,
        `ITA-1947-2025` = 12.25
      )[.data$polity_code],
      lat = c(
        `ESP-1800-2025` = 40.25,
        `FRA-1919-2025` = 46.25,
        `ITA-1947-2025` = 42.25
      )[.data$polity_code]
    )
}

testthat::test_that("R >= 1 and the long-term part <= 10 wherever R exists", {
  out <- .ryr_build(.ryr_all_cells())
  built <- out[!is.na(out$ratio_unbounded), ]
  testthat::expect_gt(nrow(built), 0L)
  testthat::expect_true(all(built$ratio_unbounded >= 1))
  testthat::expect_true(all(built$ratio_anchor >= 1))
  testthat::expect_true(all(built$ratio_level >= 1))
  testthat::expect_true(all(built$ratio_long_term <= 10))
  # Past 10 only through a bad year.
  testthat::expect_true(all(
    built$ratio_temporal[built$ratio_unbounded > 10] > 1
  ))
  # The anomalies scale the excess: no excess, no gap.
  testthat::expect_true(all(built$ratio_unbounded[built$ratio_level == 1] == 1))
  testthat::expect_equal(
    built$ratio_anomaly,
    built$ratio_spatial * built$ratio_temporal
  )
  testthat::expect_identical(nrow(out), nrow(.ryr_all_cells()))
})

testthat::test_that("every stamp of build_regime_yield_ratio() is reachable", {
  out <- .ryr_build(.ryr_all_cells())
  testthat::expect_setequal(
    unique(out$method_ratio_anchor),
    c(
      "spam_country",
      "spam_global",
      "spam_composite_country",
      "spam_composite_global",
      "spam_dominance_country",
      "spam_dominance_global",
      "spam_dominance_world",
      "spam_none"
    )
  )
  testthat::expect_setequal(
    unique(out$method_ratio_trend),
    c(
      "faostat",
      "smil_backcast",
      "pre_synthetic_n",
      "no_n_reported_pre1961",
      "n_2010_zero",
      "no_n_t",
      "no_n_2010"
    )
  )
  testthat::expect_setequal(
    unique(out$method_ratio_cropland),
    c("own", "none", "not_needed")
  )
  testthat::expect_setequal(
    unique(out$method_ratio_n_2010),
    c("own", "none", "not_needed")
  )
  testthat::expect_setequal(
    unique(out$method_ratio_spatial),
    c("lpjml", "no_cell_normal", "no_lpjml_cell")
  )
  testthat::expect_setequal(
    unique(out$method_ratio_temporal),
    c(
      "lpjml",
      "lpjml_recycled_climate",
      "no_cell_ratio",
      "no_cell_normal",
      "no_lpjml_cell"
    )
  )
  testthat::expect_setequal(
    unique(out$method_dominance),
    c("dominance_raw_faostat", "not_applicable")
  )
  tokens <- unique(unlist(strsplit(out$method_regime_yield, ";")))
  testthat::expect_setequal(tokens, c("none", "anchor_floor", "level_cap"))
})

# -- Input checks -------------------------------------------------------------

testthat::test_that("bad inputs abort with a condition class", {
  cell <- .ryr_cell(203, 15, 2010)
  testthat::expect_error(
    whep::build_regime_yield_ratio(cell, data = list(spm = 1)),
    class = "whep_regime_yield_data"
  )
  testthat::expect_error(
    whep::build_regime_yield_ratio(dplyr::select(cell, -"lat"), data = list()),
    class = "whep_regime_yield_columns"
  )
  testthat::expect_error(
    .ryr_build(dplyr::mutate(cell, item_prod_code = 99999L)),
    class = "whep_regime_yield_items"
  )
  # An empty LPJmL layer would make every anomaly 1; it is refused.
  no_lpjml <- .ryr_data()
  no_lpjml$lpjml <- no_lpjml$lpjml[0, ]
  testthat::expect_error(
    whep::build_regime_yield_ratio(cell, data = no_lpjml),
    class = "whep_regime_yield_lpjml"
  )
  no_window <- .ryr_data()
  no_window$lpjml_window <- dplyr::filter(
    no_window$lpjml_window,
    .data$year < 1994L
  )
  testthat::expect_error(
    whep::build_regime_yield_ratio(cell, data = no_window),
    class = "whep_regime_yield_lpjml"
  )
  bad_spam <- .ryr_data()
  bad_spam$spam$production_t[1] <- NA
  testthat::expect_error(
    whep::build_regime_yield_ratio(cell, data = bad_spam),
    class = "whep_regime_yield_spam"
  )
  no_spam <- .ryr_data()
  no_spam$spam <- no_spam$spam[0, ]
  testthat::expect_error(
    whep::build_regime_yield_ratio(cell, data = no_spam),
    class = "whep_regime_yield_spam"
  )
  no_land <- .ryr_data()
  no_land$cropland <- no_land$cropland[0, ]
  testthat::expect_error(
    whep::build_regime_yield_ratio(cell, data = no_land),
    class = "whep_regime_yield_columns"
  )
})

# -- Split --------------------------------------------------------------------

# National wheat yields for the bound: 1..60 t/ha in Spain (1961-2020, OECD
# Europe) and 1..10 in the USA (1961-1970, region USA); a 1950 yield of 1000
# lies outside 1961-2023 and must not count. Maize has no yields at all.
.ryr_bound_production <- function() {
  wheat <- tibble::tibble(
    year = c(1961L:2020L, 1961L:1970L, 1950L),
    polity_code = c(
      rep("ESP-1800-2025", 60L),
      rep("USA-1959-2025", 10L),
      "ESP-1800-2025"
    ),
    item_prod_code = 15L,
    tonnes = c(1:60, 1:10, 1000),
    ha = 1
  )
  tidyr::pivot_longer(
    wheat,
    c("tonnes", "ha"),
    names_to = "unit",
    values_to = "value"
  )
}

.ryr_global_max <- function() {
  stats::quantile(c(1:60, 1:10), 0.99, names = FALSE)
}

.ryr_split_cells <- function() {
  tibble::tribble(
    ~polity_code,    ~item_prod_code, ~production_t, ~rainfed_ha, ~irrigated_ha,
    ~ratio_unbounded,
    "ESP-1800-2025", 15L,  500,  100, 50, 1.8,
    "ESP-1800-2025", 15L,  0,    100, 50, 2,
    "ESP-1800-2025", 15L,  900,  0,   10, 3,
    "ESP-1800-2025", 15L,  700,  70,  0,  3,
    "ESP-1800-2025", 15L,  100,  0,   0,  2,
    "ESP-1800-2025", 15L,  100,  10,  10, NA,
    "ESP-1800-2025", 56L,  100,  10,  10, 2,
    # Mean yield 30 is under the bound, the irrigated yield 107 is over it.
    "ESP-1800-2025", 15L,  1500, 40,  10, 10,
    # Mean yield 100 is over the bound whatever R is.
    "ESP-1800-2025", 15L,  3000, 10,  20, 40,
    # Rainfed yield 0.8 is under the floor (1); R = 2 brings it to 1.
    "ESP-1800-2025", 15L,  200,  100, 50, 3,
    # Mean yield 0.67 is under the floor whatever R is.
    "ESP-1800-2025", 15L,  100,  100, 50, 2,
    # A forage grass has no FAOSTAT yields: it takes wheat's, the item that
    # directly carries one of its SPAM crops. Its absurd R of 1000 puts Y_r
    # at 0.01, under the floor; R = (500 - 100) / 50 = 8 brings it to 1.
    "ESP-1800-2025", 638L, 500,  100, 50, 1000
  )
}

.ryr_global_min <- function() {
  stats::quantile(c(1:60, 1:10), 0.01, names = FALSE)
}

testthat::test_that("the split keeps production to 1e-9", {
  prod <- .ryr_bound_production()
  out <- whep::split_regime_yield(.ryr_split_cells(), production = prod)
  kept <- out[!is.na(out$yield_rainfed), ]
  back <- kept$rainfed_ha *
    kept$yield_rainfed +
    kept$irrigated_ha * kept$yield_irrigated
  rel <- abs(back - kept$production_t) / pmax(kept$production_t, 1e-12)
  testthat::expect_true(all(rel < 1e-9))
  testthat::expect_true(all(kept$ratio >= 1))
  testthat::expect_equal(
    kept$yield_irrigated,
    kept$ratio * kept$yield_rainfed
  )
})

testthat::test_that("the bound lowers R to meet Y_max, never below 1", {
  prod <- .ryr_bound_production()
  ymax <- .ryr_global_max()
  out <- whep::split_regime_yield(.ryr_split_cells(), production = prod)
  testthat::expect_equal(
    unique(out$yield_max[out$item_prod_code == 15L]),
    ymax
  )
  clipped <- out[out$method_regime_bound == "clipped", ]
  testthat::expect_identical(nrow(clipped), 1L)
  testthat::expect_equal(clipped$yield_irrigated, ymax, tolerance = 1e-9)
  testthat::expect_gte(clipped$ratio, 1)
  testthat::expect_lt(clipped$ratio, clipped$ratio_unbounded)
  at_one <- out[out$method_regime_bound == "clipped_at_one", ]
  testthat::expect_identical(at_one$ratio, rep(1, nrow(at_one)))
  testthat::expect_true(all(at_one$yield_irrigated > ymax))
  testthat::expect_true(all(out$ratio >= 1, na.rm = TRUE))
})

testthat::test_that("the floor lowers R to meet Y_min, never below 1", {
  prod <- .ryr_bound_production()
  ymin <- .ryr_global_min()
  out <- whep::split_regime_yield(.ryr_split_cells(), production = prod)
  testthat::expect_equal(
    unique(out$yield_min[out$item_prod_code == 15L]),
    ymin
  )
  floored <- out[
    out$method_rainfed_floor == "rainfed_floor" & out$item_prod_code == 15L,
  ]
  testthat::expect_identical(nrow(floored), 1L)
  testthat::expect_equal(floored$yield_rainfed, ymin, tolerance = 1e-9)
  testthat::expect_equal(floored$ratio, 2)
  at_one <- out[out$method_rainfed_floor == "rainfed_floor_at_one", ]
  testthat::expect_true(nrow(at_one) > 0L)
  testthat::expect_true(all(at_one$ratio == 1))
  testthat::expect_true(all(at_one$yield_rainfed < ymin))
  # Wherever the floor applies and does not end at 1, Y_r meets it.
  held <- out[out$method_rainfed_floor %in% c("not_binding", "rainfed_floor"), ]
  testthat::expect_true(all(held$yield_rainfed >= ymin - 1e-9))
})

testthat::test_that("a trivial split has ratio 1 whatever R, and no bounds", {
  prod <- .ryr_bound_production()
  out <- whep::split_regime_yield(.ryr_split_cells(), production = prod)
  irr <- out[out$method_regime_split == "trivial_irrigated_only", ]
  rain <- out[out$method_regime_split == "trivial_rainfed_only", ]
  testthat::expect_identical(irr$ratio, 1)
  testthat::expect_identical(rain$ratio, 1)
  testthat::expect_equal(irr$yield_irrigated, 900 / 10)
  testthat::expect_equal(rain$yield_rainfed, 700 / 70)
  testthat::expect_identical(
    c(irr$method_regime_bound, rain$method_rainfed_floor),
    rep("not_applicable_trivial", 2)
  )
})

testthat::test_that("an item without yields is bounded via its SPAM crop", {
  prod <- .ryr_bound_production()
  out <- whep::split_regime_yield(.ryr_split_cells(), production = prod)
  forage <- out[out$item_prod_code == 638L, ]
  testthat::expect_identical(forage$method_bound_source, "bound_via_spam_crop")
  testthat::expect_equal(forage$yield_min, .ryr_global_min())
  testthat::expect_equal(forage$yield_max, .ryr_global_max())
  testthat::expect_equal(forage$ratio, 8)
  testthat::expect_equal(forage$yield_rainfed, 1)
  testthat::expect_identical(forage$method_rainfed_floor, "rainfed_floor")
  # Maize has neither its own yields nor an item directly carrying `maiz`.
  maize <- out[out$item_prod_code == 56L, ]
  testthat::expect_identical(maize$method_bound_source, "none")
  testthat::expect_identical(maize$method_regime_bound, "no_bound")
  # Wheat's own yields.
  testthat::expect_true(all(
    out$method_bound_source[out$item_prod_code == 15L] == "own_yields"
  ))
})

testthat::test_that("the regional pool falls back to the world's, stamped", {
  prod <- .ryr_bound_production()
  # The fixture has wheat yields in OECD Europe (Spain) and the USA only; a
  # Mexican cell (Central America) finds none in its region.
  cells <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~production_t, ~rainfed_ha, ~irrigated_ha,
    ~ratio_unbounded,
    "MEX-1848-2025", 15L,             400,           30,          20,
    3
  )
  out <- whep::split_regime_yield(cells, "region", production = prod)
  testthat::expect_identical(out$method_bound_source, "own_yields_global")
  testthat::expect_equal(out$yield_max, .ryr_global_max())
})

testthat::test_that("bound = 'region' pools the cell's WHEP region only", {
  prod <- .ryr_bound_production()
  cells <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~production_t, ~rainfed_ha, ~irrigated_ha,
    ~ratio_unbounded,
    "USA-1959-2025", 15L,             400,           30,          20,
    3
  )
  global <- whep::split_regime_yield(cells, production = prod)
  region <- whep::split_regime_yield(cells, "region", production = prod)
  usa_max <- stats::quantile(1:10, 0.99, names = FALSE)
  testthat::expect_identical(global$method_regime_bound, "not_binding")
  testthat::expect_identical(region$method_regime_bound, "clipped")
  testthat::expect_equal(region$yield_max, usa_max)
  testthat::expect_equal(region$yield_irrigated, usa_max, tolerance = 1e-9)
  testthat::expect_identical(region$method_yield_bound, "region")
  testthat::expect_false("region" %in% names(region))
})

testthat::test_that("every stamp of split_regime_yield() is reachable", {
  prod <- .ryr_bound_production()
  out <- whep::split_regime_yield(.ryr_split_cells(), production = prod)
  testthat::expect_setequal(
    unique(out$method_regime_split),
    c(
      "yield_ratio",
      "trivial_rainfed_only",
      "trivial_irrigated_only",
      "no_area",
      "no_ratio"
    )
  )
  testthat::expect_setequal(
    unique(out$method_regime_bound),
    c(
      "not_binding",
      "clipped",
      "clipped_at_one",
      "no_bound",
      "not_applicable_trivial",
      "not_applicable"
    )
  )
  testthat::expect_setequal(
    unique(out$method_rainfed_floor),
    c(
      "not_binding",
      "rainfed_floor",
      "rainfed_floor_at_one",
      "no_bound",
      "not_applicable_trivial",
      "not_applicable"
    )
  )
  testthat::expect_setequal(
    unique(out$method_bound_source),
    c("own_yields", "bound_via_spam_crop", "none")
  )
  none <- out[out$method_regime_split %in% c("no_area", "no_ratio"), ]
  testthat::expect_true(all(is.na(none$yield_rainfed)))
})

testthat::test_that("split inputs are checked", {
  prod <- .ryr_bound_production()
  cells <- .ryr_split_cells()
  testthat::expect_error(
    whep::split_regime_yield(
      dplyr::select(cells, -"ratio_unbounded"),
      production = prod
    ),
    class = "whep_regime_yield_columns"
  )
  negative <- dplyr::mutate(cells, rainfed_ha = -1)
  testthat::expect_error(
    whep::split_regime_yield(negative, production = prod),
    class = "whep_regime_yield_columns"
  )
  testthat::expect_error(
    whep::split_regime_yield(
      cells,
      production = dplyr::bind_rows(prod, prod)
    ),
    class = "whep_regime_yield_production"
  )
})

# -- Inputs that do not depend on the cells: read once per cache ---------------

# The readers a build reaches when `data` does not carry the input, serving
# the fixtures and counting their calls (the returned environment, by input).
# `cropland` and `lpjml` stay in `data`: they depend on the years of `cells`.
.ryr_counted_readers <- function(env = parent.frame()) {
  calls <- new.env(parent = emptyenv())
  count <- function(name) {
    assign(name, (calls[[name]] %||% 0L) + 1L, envir = calls)
  }
  luh2_cft <- whep:::.read_luh2_cft
  testthat::local_mocked_bindings(
    .read_spam_country_totals = function(...) {
      count("spam")
      whep:::.ryr_spam_totals(.ryr_spam_fixture())
    },
    read_spam_yields = function(...) {
      rlang::abort(
        "build_regime_yield_ratio() must stream SPAM totals, not call read_spam_yields()."
      )
    },
    whep_read_file = function(file_alias, ...) {
      count(file_alias)
      switch(
        file_alias,
        "faostat-fertilizer-nutrients" = .ryr_fert_fixture(),
        "faostat-production" = .ryr_production_fixture(),
        rlang::abort(paste("unexpected read of", file_alias))
      )
    },
    .read_luh2_cft = function(...) {
      count("luh2")
      luh2_cft(.ryr_luh2_fixture())
    },
    .ryr_read_lpjml_window = function(run_dir) {
      count("window")
      .ryr_window_fixture()
    },
    .ryr_read_lpjml_grid = function(run_dir) {
      count("grid")
      .ryr_grid_fixture()
    },
    .package = "whep",
    .env = env
  )
  calls
}

# How often each reader was called, 0 for one never reached.
.ryr_call_counts <- function(calls) {
  inputs <- c(
    "spam",
    "faostat-fertilizer-nutrients",
    "faostat-production",
    "window",
    "grid",
    "luh2"
  )
  vapply(inputs, \(input) calls[[input]] %||% 0L, integer(1)) |>
    unname()
}

# Two builds that differ in their cells alone: the first has one Spanish
# cell, the second both, so Spain's LPJmL maize normaliser is not the same
# in the two. Both reach the SPAM totals, the synthetic N, the Linum
# dominance, the USSR's LUH2 back-cast, the window and the grid.
.ryr_two_builds <- function() {
  list(
    dplyr::bind_rows(
      .ryr_cell(203, 56, 2010),
      .ryr_cell(203, 772, 2010),
      .ryr_cell(68, 772, 2010),
      .ryr_cell(228, 56, 1950)
    ),
    dplyr::bind_rows(
      .ryr_cell(203, 56, 2000),
      tibble::tibble(
        lon = -3.75,
        lat = 40.25,
        polity_code = "ESP-1800-2025",
        item_prod_code = 56L,
        year = 2000L
      ),
      .ryr_cell(203, 772, 2000),
      .ryr_cell(228, 15, 1950)
    )
  )
}

testthat::test_that("a shared cache reads each input that ignores the cells once", {
  calls <- .ryr_counted_readers()
  data <- list(
    cropland = .ryr_cropland_fixture(),
    lpjml = .ryr_lpjml_fixture()
  )
  builds <- .ryr_two_builds()
  alone <- purrr::map(builds, \(cells) {
    whep::build_regime_yield_ratio(cells, data = data)
  })
  testthat::expect_identical(.ryr_call_counts(calls), rep(2L, 6L))
  rm(list = ls(calls), envir = calls)
  data$cache <- new.env(parent = emptyenv())
  shared <- purrr::map(builds, \(cells) {
    whep::build_regime_yield_ratio(cells, data = data)
  })
  testthat::expect_identical(.ryr_call_counts(calls), rep(1L, 6L))
  testthat::expect_identical(shared, alone)
  # The injected-input build the other tests check by hand gives the same.
  injected <- purrr::map(builds, \(cells) {
    whep::build_regime_yield_ratio(cells, data = .ryr_data())
  })
  testthat::expect_identical(shared, injected)
})

testthat::test_that("the country LPJmL normaliser follows the cells of each call", {
  .ryr_counted_readers()
  data <- list(
    cropland = .ryr_cropland_fixture(),
    lpjml = .ryr_lpjml_fixture(),
    cache = new.env(parent = emptyenv())
  )
  builds <- .ryr_two_builds()
  one_cell <- whep::build_regime_yield_ratio(builds[[1]], data = data)
  two_cells <- whep::build_regime_yield_ratio(builds[[2]], data = data)
  maize_2010 <- one_cell[
    one_cell$item_prod_code == 56L & one_cell$year == 2010L,
  ]
  maize_2000 <- two_cells[
    two_cells$item_prod_code == 56L & two_cells$year == 2000L,
  ]
  # Alone in Spain the cell is the country, so its spatial part is 1; with
  # its dry neighbour the country's maize is 2.5 and the cell's 4 is 1.6.
  testthat::expect_equal(maize_2010$ratio_spatial, 1)
  testthat::expect_equal(max(maize_2000$ratio_spatial), 1.6)
})

testthat::test_that("a cache is an environment and an absent one reads each call", {
  testthat::expect_error(
    whep::build_regime_yield_ratio(
      .ryr_cell(203, 15, 2010),
      data = list(cache = list())
    ),
    class = "whep_regime_yield_data"
  )
  reads <- 0L
  read <- function() {
    reads <<- reads + 1L
    "table"
  }
  cache <- new.env(parent = emptyenv())
  stored <- c(
    whep:::.ryr_once(list(cache = cache), "key", read()),
    whep:::.ryr_once(list(cache = cache), "key", read())
  )
  testthat::expect_identical(stored, c("table", "table"))
  testthat::expect_identical(reads, 1L)
  whep:::.ryr_once(list(), "key", read())
  whep:::.ryr_once(list(), "key", read())
  testthat::expect_identical(reads, 3L)
})

# -- Constants and example ----------------------------------------------------

testthat::test_that("the Linum and Hemp products match primary_double.csv", {
  path <- system.file(
    "extdata",
    "harmonization",
    "primary_double.csv",
    package = "whep"
  )
  double <- utils::read.csv(path, stringsAsFactors = FALSE)
  products <- whep:::.ryr_dominance_products()
  linum <- double$item_prod_code[double$Item_area == "Linum"]
  hemp <- double$item_prod_code[double$Item_area == "Hemp"]
  # Flax fibre is 771 both in primary_double.csv and in the raw FAOSTAT pin
  # the dominance reads; primary_double.csv named 773 until whep#1302.
  testthat::expect_setequal(
    linum,
    unlist(products[1, c("seed_code", "fibre_code")])
  )
  testthat::expect_identical(products$fibre_code[1], 771L)
  testthat::expect_setequal(
    hemp,
    unlist(products[2, c("seed_code", "fibre_code")])
  )
  mapping <- whep::regime_yield_crop_mapping
  testthat::expect_identical(
    mapping$spam_crop[
      match(c(333L, 771L, 773L, 336L, 777L), mapping$item_prod_code)
    ],
    c("ooil", "ofib", "ofib", "ooil", "ofib")
  )
})

testthat::test_that("the example returns the documented schema", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::build_regime_yield_ratio(example = TRUE)
  built <- .ryr_build(.ryr_cell(203, 15, 2010))
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_setequal(
    setdiff(names(out), c("area_code", "polity_area_code", "polity_code")),
    setdiff(names(built), "polity_code")
  )
  pointblank::expect_col_vals_gte(out, "ratio_unbounded", 1, na_pass = TRUE)
  pointblank::expect_col_vals_lte(out, "ratio_long_term", 10, na_pass = TRUE)
  testthat::expect_type(out$item_prod_code, "integer")
  testthat::expect_type(out$reporting_polity_code, "character")
})

# -- Native polity_code inputs and exact parity (Policy 11, #1674) ------------

testthat::test_that("build_regime_yield_ratio() runs natively on polity_code-only inputs", {
  pol_cells <- dplyr::bind_rows(
    .ryr_all_cells(),
    .ryr_cell(185, 56, 1961),
    .ryr_cell(185, 56, 1950),
    .ryr_cell(228, 56, 1950),
    .ryr_cell(228, 56, 1961)
  )
  pol_fert <- .ryr_fert_fixture() |>
    dplyr::transmute(
      area_code = as.integer(.data[["Area Code"]]),
      year = as.integer(.data$Year),
      synthetic_n_t = as.numeric(.data$Value)
    ) |>
    whep::add_polity_code(code_column = "area_code", year_column = "year") |>
    dplyr::select("polity_code", "year", "synthetic_n_t")
  pol_prod <- .ryr_production_fixture() |>
    dplyr::filter(.data$Element == "Production") |>
    dplyr::transmute(
      area_code = as.integer(.data[["Area Code"]]),
      item_prod_code = as.integer(.data[["Item Code"]]),
      year = as.integer(.data$Year),
      value = as.numeric(.data$Value)
    ) |>
    whep::add_polity_code(code_column = "area_code", year_column = "year") |>
    dplyr::select("polity_code", "item_prod_code", "year", "value")

  raw_data <- .ryr_data()
  pol_data <- raw_data
  pol_data$fertilizer <- pol_fert
  pol_data$faostat_production <- pol_prod

  from_raw_pins <- whep::build_regime_yield_ratio(pol_cells, data = raw_data)
  native <- whep::build_regime_yield_ratio(pol_cells, data = pol_data)

  testthat::expect_false("area_code" %in% names(native))
  testthat::expect_false("area_code" %in% names(from_raw_pins))
  testthat::expect_true(all(
    c(
      "polity_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry"
    ) %in%
      names(native)
  ))
  testthat::expect_equal(native, from_raw_pins, tolerance = 1e-12)
})

testthat::test_that("multi-interval polity resolves its own same-family 2010 N intensity", {
  data <- .ryr_data()
  data$fertilizer <- dplyr::bind_rows(
    data$fertilizer,
    tibble::tibble(
      `Area Code` = 185L,
      Year = 2020L,
      Value = 600,
      Element = "Agricultural Use",
      Item = "Nutrient nitrogen N (total)"
    )
  )
  data$cropland <- dplyr::bind_rows(
    data$cropland,
    tibble::tibble(
      polity_code = "RUS-2014-2025",
      year = 2020L,
      cropland_ha = 1000
    )
  )
  cell_2020 <- tibble::tibble(
    lon = 37.25,
    lat = 55.75,
    polity_code = "RUS-2014-2025",
    item_prod_code = 56L,
    year = 2020L
  )
  out <- whep::build_regime_yield_ratio(cell_2020, data = data)
  # RUS-2014-2025 (0.6 t/ha in 2020) matches same-family RUS-1991-2014 (0.3 t/ha in 2010)
  testthat::expect_identical(out$method_ratio_n_2010, "own")
  testthat::expect_identical(out$method_ratio_trend, "faostat")
  testthat::expect_equal(out$ratio_level, 1 + (6 - 1) * (0.6 / 0.3))
})

testthat::test_that("split_regime_yield() and .ryr_item_split() run natively on polity_code", {
  prod_pol <- .ryr_bound_production()
  cells_pol <- .ryr_split_cells()

  for (b in c("global", "region")) {
    out_pol <- whep::split_regime_yield(cells_pol, b, production = prod_pol)
    testthat::expect_false("area_code" %in% names(out_pol))
    testthat::expect_true("polity_code" %in% names(out_pol))
  }

  # Regional fallback to global for a polity with no regional yields (Mexico).
  mex_pol <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~production_t, ~rainfed_ha, ~irrigated_ha,
    ~ratio_unbounded,
    "MEX-1848-2025", 15L,             400,           30,          20,
    3
  )
  mex_out <- whep::split_regime_yield(mex_pol, "region", production = prod_pol)
  testthat::expect_identical(mex_out$method_bound_source, "own_yields_global")
  testthat::expect_equal(mex_out$yield_max, .ryr_global_max())

  # .ryr_item_split() runs natively on polity_code.
  item_pol <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~production_t, ~rainfed_ha, ~irrigated_ha,
    -3.25, 40.25, "ESP-1800-2025", 15L,             2010L, 500,           100,         50
  )
  sp_pol <- whep:::.ryr_item_split(
    item_pol,
    production = prod_pol,
    data = .ryr_data()
  )
  testthat::expect_false("area_code" %in% names(sp_pol))
  testthat::expect_true("polity_code" %in% names(sp_pol))
  testthat::expect_gt(sp_pol$ratio, 1)

  # Missing territorial key aborts with whep_regime_yield_columns.
  testthat::expect_error(
    whep::build_regime_yield_ratio(
      dplyr::select(item_pol, "lon", "lat", "item_prod_code", "year"),
      data = .ryr_data()
    ),
    class = "whep_regime_yield_columns"
  )
  testthat::expect_error(
    whep::split_regime_yield(
      dplyr::select(cells_pol, -"polity_code"),
      production = prod_pol
    ),
    class = "whep_regime_yield_columns"
  )
})

testthat::test_that("the shared builds and their data were never mutated", {
  expect_memo_fixtures_untouched("ryr_")
  testthat::expect_identical(.ryr_shared_data(), .ryr_data())
})

testthat::test_that("build_regime_yield_ratio() streams SPAM totals identically without yield files (#1825)", {
  base <- withr::local_tempdir()
  ext <- file.path(base, "2010", "extracted")
  dir.create(ext, recursive = TRUE)

  write_member <- function(fname, letter, tech, unit, whea, maiz) {
    suffix <- if (identical(tech, "I")) "_i" else "_r"
    df <- data.frame(
      iso3 = c("ESP", "ESP", "FRA"),
      alloc_key = c("A1", "A2", "A3"),
      cell5m = c(10L, 20L, 30L),
      x = c(-3.25, -3.75, 2.25),
      y = c(40.25, 40.25, 46.25),
      rec_type = letter,
      tech_type = tech,
      unit = unit,
      name_cntr = c("Spain", "Spain", "France"),
      name_adm1 = c("M", "T", "P"),
      name_adm2 = c("M", "T", "P"),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    df[[paste0("whea", suffix)]] <- whea
    df[[paste0("maiz", suffix)]] <- maiz
    utils::write.csv(df, file.path(ext, fname), row.names = FALSE)
  }

  write_member(
    "spam_2010_harvested_area_i.csv",
    "H",
    "I",
    "ha",
    c(40, 60, 0),
    c(10, 0, 0)
  )
  write_member(
    "spam_2010_harvested_area_r.csv",
    "H",
    "R",
    "ha",
    c(150, 250, 500),
    c(5, 5, 0)
  )
  write_member(
    "spam_2010_production_i.csv",
    "P",
    "I",
    "mt",
    c(200, 300, 0),
    c(60, 0, 0)
  )
  write_member(
    "spam_2010_production_r.csv",
    "P",
    "R",
    "mt",
    c(450, 750, 3500),
    c(5, 5, 0)
  )
  write_member(
    "spam_2010_yield_i.csv",
    "Y",
    "I",
    "kg/ha",
    c(5000, 5000, 0),
    c(6000, 0, 0)
  )
  write_member(
    "spam_2010_yield_r.csv",
    "Y",
    "R",
    "kg/ha",
    c(3000, 3000, 7000),
    c(1000, 1000, 0)
  )

  spam_tbl <- whep::read_spam_yields("2010", dir = base)
  # Remove yield CSVs to prove the default streaming path never reads them.
  unlink(c(
    file.path(ext, "spam_2010_yield_i.csv"),
    file.path(ext, "spam_2010_yield_r.csv")
  ))

  cells <- dplyr::bind_rows(
    .ryr_cell(203, 15, 2010),
    .ryr_cell(68, 15, 2010),
    .ryr_cell(203, 56, 2010)
  )
  data_injected <- .ryr_data()
  data_injected$spam <- spam_tbl
  data_streamed <- data_injected
  data_streamed$spam <- NULL

  withr::local_envvar(WHEP_SPAM_DIR = base)
  out_injected <- whep::build_regime_yield_ratio(cells, data = data_injected)
  out_streamed <- whep::build_regime_yield_ratio(cells, data = data_streamed)

  testthat::expect_identical(out_streamed, out_injected)
})

testthat::test_that("split_regime_yield() strips .cb_extracts and filters bound years before bounds (#1832)", {
  prod_clean <- .ryr_bound_production()
  prod_heavy <- dplyr::bind_rows(
    prod_clean,
    tibble::tibble(
      year = c(1850L, 1960L, 2010L),
      polity_code = c("ESP-1800-2025", "ESP-1800-2025", "ESP-1800-2025"),
      item_prod_code = c(15L, 15L, 15L),
      unit = c("tonnes", "ha", "heads"),
      value = c(9999, 1, 500)
    )
  ) |>
    dplyr::mutate(extra_col = "unused")
  extracts <- list(fake_extract = seq_len(100L))
  attr(prod_heavy, ".cb_extracts") <- extracts

  # Works on both tibble and data.table without mutating caller's attribute.
  for (obj in list(prod_heavy, data.table::as.data.table(prod_heavy))) {
    attr(obj, ".cb_extracts") <- extracts
    trimmed <- whep:::.ryr_trim_production(obj)
    testthat::expect_s3_class(trimmed, "tbl_df")
    testthat::expect_null(attr(trimmed, ".cb_extracts"))
    testthat::expect_null(attr(trimmed, ".internal.selfref"))
    testthat::expect_true(all(trimmed$year %in% 1961:2023))
    testthat::expect_true(all(trimmed$unit %in% c("tonnes", "ha")))
    testthat::expect_false("extra_col" %in% names(trimmed))
    testthat::expect_identical(attr(obj, ".cb_extracts"), extracts)
  }

  # Spy on .ryr_yield_bounds() to prove split_regime_yield() strips
  # .cb_extracts and limits years/units before computing bounds, both when
  # `production` is passed and when fetched from get_primary_production().
  seen <- list()
  real_bounds <- whep:::.ryr_yield_bounds
  testthat::local_mocked_bindings(
    get_primary_production = function(years = NULL, ...) prod_heavy,
    .ryr_yield_bounds = function(production, bound, items) {
      seen[[length(seen) + 1L]] <<- list(
        has_attr = !is.null(attr(production, ".cb_extracts")),
        years_ok = all(production$year %in% 1961:2023),
        units_ok = all(production$unit %in% c("tonnes", "ha")),
        has_extra = "extra_col" %in% names(production)
      )
      real_bounds(production, bound, items)
    },
    .package = "whep"
  )

  cells <- .ryr_split_cells()
  out_clean <- whep::split_regime_yield(cells, production = prod_clean)
  out_passed <- whep::split_regime_yield(cells, production = prod_heavy)
  out_fetched <- whep::split_regime_yield(cells)

  testthat::expect_identical(out_passed, out_clean)
  testthat::expect_identical(out_fetched, out_clean)
  testthat::expect_length(seen, 3L)
  for (obs in seen) {
    testthat::expect_false(obs$has_attr)
    testthat::expect_true(obs$years_ok)
    testthat::expect_true(obs$units_ok)
    testthat::expect_false(obs$has_extra)
  }
})

# -- LPJmL stand-forcing alignment diagnostic (#1523) -------------------------

testthat::test_that(".diagnose_lpjml_stands() reports zero gaps on full stand coverage", {
  cells <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    -3.25, 40.25, "ESP-1800-2025", 15L,             2010L, 120,         80,
    -3.25, 40.25, "ESP-1800-2025", 56L,             2010L, 40,          60
  )
  lpjml <- dplyr::bind_rows(
    .ryr_lpjml_row(
      -3.25,
      40.25,
      2010L,
      "temperate cereals",
      100,
      300,
      0.2,
      0.1
    ),
    .ryr_lpjml_row(-3.25, 40.25, 2010L, "maize", 100, 250, 0.1, 0.1)
  )
  diag <- whep:::.diagnose_lpjml_stands(
    cells,
    lpjml,
    lpjml_grid = tibble::tibble(lon = -3.25, lat = 40.25)
  )
  irr <- diag$summary[diag$summary$regime == "irrigated", ]
  rf <- diag$summary[diag$summary$regime == "rainfed", ]
  testthat::expect_identical(irr$n_rows, 2L)
  testthat::expect_identical(irr$n_matched, 2L)
  testthat::expect_identical(irr$n_missing_lpjml_stand, 0L)
  testthat::expect_equal(irr$missing_row_share, 0)
  testthat::expect_equal(irr$total_ha, 140)
  testthat::expect_equal(irr$matched_ha, 140)
  testthat::expect_equal(irr$missing_lpjml_stand_ha, 0)
  testthat::expect_equal(irr$missing_lpjml_stand_share, 0)
  testthat::expect_equal(irr$vintage_mismatch_ha, 0)
  testthat::expect_equal(irr$outside_lpjml_grid_ha, 0)
  testthat::expect_equal(rf$total_ha, 160)
  testthat::expect_equal(rf$missing_lpjml_stand_ha, 0)
  testthat::expect_equal(rf$missing_lpjml_stand_share, 0)
  testthat::expect_setequal(unique(diag$by_cause$cause), "matched")
  testthat::expect_equal(diag$by_cause$ha_share, c(1, 1))
})

testthat::test_that(".diagnose_lpjml_stands() separates all stand-gap causes and conserves area", {
  # Five cells exercising every cause for irrigated cropland:
  # - (-3.25, 40.25): wheat matched (50 ha), cotton (others) absent from cell (20 ha)
  # - (-3.75, 40.25): maize rainfed-only in LPJmL while irrigated in WHEP (10 ha)
  # - ( 2.25, 46.25): inside LPJmL grid, no crop stand at all (15 ha)
  # - (12.25, 42.25): outside LPJmL grid (5 ha)
  cells <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    -3.25, 40.25, "ESP-1800-2025", 15L,             2010L, 100,         50,
    -3.25, 40.25, "ESP-1800-2025", 328L,            2010L, 30,          20,
    -3.75, 40.25, "ESP-1800-2025", 56L,             2010L, 40,          10,
    2.25,  46.25, "FRA-1919-2025", 15L,             2010L, 25,          15,
    12.25, 42.25, "ITA-1947-2025", 15L,             2010L, 5,           5
  )
  lpjml <- dplyr::bind_rows(
    .ryr_lpjml_row(
      -3.25,
      40.25,
      2010L,
      "temperate cereals",
      100,
      300,
      0.2,
      0.1
    ),
    .ryr_lpjml_row(
      -3.75,
      40.25,
      2010L,
      "maize",
      120,
      NA_real_,
      0.15,
      NA_real_
    )
  )
  grid <- tibble::tibble(
    lon = c(-3.25, -3.75, 2.25),
    lat = c(40.25, 40.25, 46.25)
  )
  diag <- whep:::.diagnose_lpjml_stands(cells, lpjml, lpjml_grid = grid)

  irr <- diag$summary[diag$summary$regime == "irrigated", ]
  testthat::expect_identical(irr$n_rows, 5L)
  testthat::expect_identical(irr$n_matched, 1L)
  testthat::expect_identical(irr$n_missing_lpjml_stand, 4L)
  testthat::expect_equal(irr$total_ha, 100)
  testthat::expect_equal(irr$matched_ha, 50)
  testthat::expect_equal(irr$missing_lpjml_stand_ha, 50)
  testthat::expect_equal(irr$missing_lpjml_stand_share, 0.5)
  testthat::expect_equal(irr$vintage_mismatch_ha, 45)
  testthat::expect_equal(irr$outside_lpjml_grid_ha, 5)
  # Conservation invariants across summary, by_cause, and by_cft.
  testthat::expect_equal(
    irr$matched_ha + irr$missing_lpjml_stand_ha,
    irr$total_ha
  )
  testthat::expect_equal(
    irr$vintage_mismatch_ha + irr$outside_lpjml_grid_ha,
    irr$missing_lpjml_stand_ha
  )

  irr_causes <- diag$by_cause[diag$by_cause$regime == "irrigated", ]
  by_name <- stats::setNames(irr_causes$ha, irr_causes$cause)
  testthat::expect_equal(
    by_name[sort(names(by_name))],
    c(
      lpjml_crop_absent_from_cell = 20,
      lpjml_crop_other_regime_only = 10,
      matched = 50,
      no_lpjml_crop_stand_in_cell = 15,
      outside_lpjml_grid = 5
    )
  )
  testthat::expect_equal(sum(irr_causes$ha), irr$total_ha)
  testthat::expect_equal(sum(irr_causes$ha_share), 1)

  irr_cft <- diag$by_cft[diag$by_cft$regime == "irrigated", ]
  testthat::expect_equal(
    sum(irr_cft$missing_lpjml_stand_ha),
    irr$missing_lpjml_stand_ha
  )
  others_row <- irr_cft[irr_cft$lpjml_crop == "others", ]
  testthat::expect_equal(others_row$missing_lpjml_stand_ha, 20)
  testthat::expect_equal(others_row$missing_lpjml_stand_share, 1)

  # Rainfed matches on both wheat (-3.25) and maize (-3.75): 140 of 200 ha.
  rf <- diag$summary[diag$summary$regime == "rainfed", ]
  testthat::expect_equal(rf$total_ha, 200)
  testthat::expect_equal(rf$matched_ha, 140)
  testthat::expect_equal(rf$missing_lpjml_stand_ha, 60)
  testthat::expect_equal(rf$missing_lpjml_stand_share, 0.3)

  # Standalone call with an unmapped item flags "unmapped_item" cleanly.
  unmapped <- dplyr::bind_rows(
    cells[1, ],
    tibble::tibble(
      lon = -3.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      item_prod_code = 99999L,
      year = 2010L,
      rainfed_ha = 0,
      irrigated_ha = 10
    )
  )
  diag_u <- whep:::.diagnose_lpjml_stands(unmapped, lpjml, lpjml_grid = grid)
  u_cause <- diag_u$by_cause[
    diag_u$by_cause$regime == "irrigated" &
      diag_u$by_cause$cause == "unmapped_item",
  ]
  testthat::expect_identical(u_cause$n_rows, 1L)
  testthat::expect_equal(u_cause$ha, 10)
})

testthat::test_that(".diagnose_lpjml_stands() handles zero-area and empty edge cases without NaN", {
  lpjml <- .ryr_lpjml_row(
    -3.25,
    40.25,
    2010L,
    "temperate cereals",
    100,
    NA,
    0.2,
    NA
  )
  grid <- tibble::tibble(lon = -3.25, lat = 40.25)

  # 1. Rainfed-only region: irrigated_ha == 0 on every row.
  rf_only <- tibble::tibble(
    lon = -3.25,
    lat = 40.25,
    item_prod_code = 15L,
    year = 2010L,
    rainfed_ha = 100,
    irrigated_ha = 0
  )
  d_rf <- whep:::.diagnose_lpjml_stands(rf_only, lpjml, lpjml_grid = grid)
  irr_zero <- d_rf$summary[d_rf$summary$regime == "irrigated", ]
  testthat::expect_identical(irr_zero$n_rows, 0L)
  testthat::expect_true(is.na(irr_zero$missing_row_share))
  testthat::expect_false(is.nan(irr_zero$missing_row_share))
  testthat::expect_equal(irr_zero$total_ha, 0)
  testthat::expect_equal(irr_zero$missing_lpjml_stand_ha, 0)
  testthat::expect_true(is.na(irr_zero$missing_lpjml_stand_share))
  testthat::expect_false(is.nan(irr_zero$missing_lpjml_stand_share))

  # 2. All-zero hectares on both regimes.
  both_zero <- dplyr::mutate(rf_only, rainfed_ha = 0, irrigated_ha = 0)
  d_zero <- whep:::.diagnose_lpjml_stands(both_zero, lpjml, lpjml_grid = grid)
  testthat::expect_identical(d_zero$summary$n_rows, c(0L, 0L))
  testthat::expect_equal(d_zero$summary$total_ha, c(0, 0))
  testthat::expect_true(all(is.na(d_zero$summary$missing_lpjml_stand_share)))
  testthat::expect_false(any(is.nan(d_zero$summary$missing_lpjml_stand_share)))
  testthat::expect_identical(nrow(d_zero$by_cause), 0L)
  testthat::expect_identical(nrow(d_zero$by_cft), 0L)

  # 3. Empty 0-row cells input.
  d_empty <- whep:::.diagnose_lpjml_stands(
    rf_only[0, ],
    lpjml,
    lpjml_grid = grid
  )
  testthat::expect_identical(nrow(d_empty$summary), 0L)
  testthat::expect_identical(nrow(d_empty$by_cause), 0L)
  testthat::expect_identical(nrow(d_empty$by_cft), 0L)
  testthat::expect_true("missing_lpjml_stand_ha" %in% names(d_empty$summary))
})

testthat::test_that(".diagnose_lpjml_stands() supports key-only cells, yield-only lpjml, and validates inputs", {
  cells_key <- tibble::tibble(
    lon = c(-3.25, -3.25),
    lat = c(40.25, 40.25),
    item_prod_code = c(15L, 328L),
    year = 2010L
  )
  # Yield-only lpjml (no stand_frac_* columns) with underscored CFT name.
  lpjml_yld <- tibble::tibble(
    lon = -3.25,
    lat = 40.25,
    year = 2010L,
    lpjml_crop = "temperate_cereals",
    yield_rainfed = 100,
    yield_irrigated = 250
  )
  d_key <- whep:::.diagnose_lpjml_stands(cells_key, lpjml_yld)
  irr <- d_key$summary[d_key$summary$regime == "irrigated", ]
  testthat::expect_identical(irr$n_rows, 2L)
  testthat::expect_identical(irr$n_matched, 1L)
  testthat::expect_identical(irr$n_missing_lpjml_stand, 1L)
  testthat::expect_equal(irr$missing_row_share, 0.5)
  testthat::expect_true(is.na(irr$total_ha))
  testthat::expect_true(is.na(irr$missing_lpjml_stand_ha))
  testthat::expect_true(is.na(irr$missing_lpjml_stand_share))

  # Failure branches abort with whep_lpjml_stand_alignment.
  testthat::expect_error(
    whep:::.diagnose_lpjml_stands(dplyr::select(cells_key, -"lat"), lpjml_yld),
    class = "whep_lpjml_stand_alignment"
  )
  testthat::expect_error(
    whep:::.diagnose_lpjml_stands(
      dplyr::mutate(cells_key, irrigated_ha = 10),
      lpjml_yld
    ),
    class = "whep_lpjml_stand_alignment"
  )
  testthat::expect_error(
    whep:::.diagnose_lpjml_stands(
      dplyr::mutate(cells_key, rainfed_ha = 10, irrigated_ha = -1),
      lpjml_yld
    ),
    class = "whep_lpjml_stand_alignment"
  )
  testthat::expect_error(
    whep:::.diagnose_lpjml_stands(
      cells_key,
      dplyr::select(lpjml_yld, -"yield_irrigated", -"yield_rainfed")
    ),
    class = "whep_lpjml_stand_alignment"
  )
  testthat::expect_error(
    whep:::.diagnose_lpjml_stands(
      cells_key,
      lpjml_yld,
      lpjml_grid = tibble::tibble(lon = -3.25)
    ),
    class = "whep_lpjml_stand_alignment"
  )
})

testthat::test_that("build_regime_yield_ratio() attaches stand-alignment provenance with zero numeric change", {
  cells_keys <- dplyr::bind_rows(
    .ryr_cell(203, 15, 2010),
    .ryr_cell(106, 15, 2010)
  )
  cells_areas <- dplyr::mutate(
    cells_keys,
    rainfed_ha = c(100, 40),
    irrigated_ha = c(60, 20)
  )
  out_keys <- whep::build_regime_yield_ratio(cells_keys, data = .ryr_data())
  out_areas <- whep::build_regime_yield_ratio(cells_areas, data = .ryr_data())

  # All columns and numeric values are bit-for-bit identical whether area
  # columns were supplied or not.
  out_areas_tbl <- out_areas
  out_keys_tbl <- out_keys
  attr(out_areas_tbl, "lpjml_stand_alignment") <- NULL
  attr(out_keys_tbl, "lpjml_stand_alignment") <- NULL
  testthat::expect_identical(out_areas_tbl, out_keys_tbl)
  for (col in names(out_keys)) {
    testthat::expect_identical(out_areas[[col]], out_keys[[col]])
  }

  # Provenance attribute reports exact missing irrigated ha & share when areas
  # are present (Italy's 20 ha off-grid out of 80 ha = 25%).
  align_areas <- attr(out_areas, "lpjml_stand_alignment")
  testthat::expect_true(is.list(align_areas))
  irr_a <- align_areas$summary[align_areas$summary$regime == "irrigated", ]
  testthat::expect_equal(irr_a$total_ha, 80)
  testthat::expect_equal(irr_a$matched_ha, 60)
  testthat::expect_equal(irr_a$missing_lpjml_stand_ha, 20)
  testthat::expect_equal(irr_a$missing_lpjml_stand_share, 0.25)
  testthat::expect_equal(irr_a$outside_lpjml_grid_ha, 20)

  # Key-only build still reports exact row counts.
  align_keys <- attr(out_keys, "lpjml_stand_alignment")
  irr_k <- align_keys$summary[align_keys$summary$regime == "irrigated", ]
  testthat::expect_identical(irr_k$n_rows, 2L)
  testthat::expect_identical(irr_k$n_missing_lpjml_stand, 1L)
  testthat::expect_equal(irr_k$missing_row_share, 0.5)
  testthat::expect_true(is.na(irr_k$missing_lpjml_stand_ha))

  # .ryr_item_split() forwards the area-weighted attribute from the ratio build.
  split_in <- dplyr::mutate(cells_areas, production_t = c(500, 120))
  sp <- whep:::.ryr_item_split(
    split_in,
    production = .ryr_bound_production(),
    data = .ryr_data()
  )
  sp_align <- attr(sp, "lpjml_stand_alignment")
  testthat::expect_identical(sp_align$summary, align_areas$summary)
})

testthat::test_that("stand diagnostics collapse duplicate LPJmL rows by OR and exported functions preserve restricted provenance", {
  cells <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    -3.25, 40.25, "ESP-1800-2025", 15L,             2010L, 100,         60
  )
  # Two LPJmL rows for the same cell/year/crop: one has rainfed only, the other
  # has irrigated only. Collapsing by OR must mark both regimes matched.
  lpjml_dup <- dplyr::bind_rows(
    .ryr_lpjml_row(
      -3.25,
      40.25,
      2010L,
      "temperate cereals",
      100,
      NA_real_,
      0.2,
      NA_real_
    ),
    .ryr_lpjml_row(
      -3.25,
      40.25,
      2010L,
      "temperate cereals",
      NA_real_,
      300,
      NA_real_,
      0.1
    )
  )
  diag <- whep:::.diagnose_lpjml_stands(
    cells,
    lpjml_dup,
    lpjml_grid = tibble::tibble(lon = -3.25, lat = 40.25)
  )
  testthat::expect_identical(diag$summary$n_missing_lpjml_stand, c(0L, 0L))
  testthat::expect_equal(diag$summary$matched_ha, c(60, 100))

  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  c_base <- .ryr_cell(203, 15, 2010)
  d_base <- .ryr_data()

  out_c <- whep::build_regime_yield_ratio(
    whep::whep_carry_access(c_base, tag),
    data = d_base
  )
  testthat::expect_identical(whep::whep_data_access(out_c), "restricted")

  d_spam <- d_base
  d_spam$spam <- whep::whep_carry_access(d_base$spam, tag)
  out_d <- whep::build_regime_yield_ratio(c_base, data = d_spam)
  testthat::expect_identical(whep::whep_data_access(out_d), "restricted")

  split_cells <- .ryr_split_cells()
  prod <- .ryr_bound_production()
  sp_c <- whep::split_regime_yield(
    whep::whep_carry_access(split_cells, tag),
    production = prod
  )
  testthat::expect_identical(whep::whep_data_access(sp_c), "restricted")

  sp_p <- whep::split_regime_yield(
    split_cells,
    production = whep::whep_carry_access(prod, tag)
  )
  testthat::expect_identical(whep::whep_data_access(sp_p), "restricted")
})

# -- Expanded offline branch, invariant & edge-case coverage ------------------

testthat::test_that("pre-1913 builds skip fertilizer and cropland reads completely", {
  # If all requested years precede 1913, neither cropland nor fertilizer is read.
  testthat::local_mocked_bindings(
    get_arable_permanent_land = function(...) {
      rlang::abort("get_arable_permanent_land() must not be called pre-1913")
    },
    whep_read_file = function(file_alias, ...) {
      rlang::abort(paste("unexpected read:", file_alias))
    },
    .package = "whep"
  )
  d <- .ryr_data()
  d$cropland <- NULL
  d$fertilizer <- NULL
  cell_1900 <- .ryr_cell(203, 15, 1900)
  out <- whep::build_regime_yield_ratio(cell_1900, data = d)
  testthat::expect_identical(out$method_ratio_trend, "pre_synthetic_n")
  testthat::expect_identical(out$method_ratio_n_2010, "not_needed")
  testthat::expect_identical(out$method_ratio_cropland, "not_needed")
  testthat::expect_identical(out$ratio_level, 1)
  testthat::expect_identical(out$ratio_unbounded, 1)
})

testthat::test_that("missing or zero cropland yields no_cropland stamp and NA ratio (never Inf)", {
  d_miss <- .ryr_data()
  # Remove Spain's 2000 cropland while keeping 2000 N and 2010 N+cropland.
  d_miss$cropland <- dplyr::filter(
    d_miss$cropland,
    !(.data$polity_code == "ESP-1800-2025" & .data$year == 2000L)
  )
  out_miss <- whep::build_regime_yield_ratio(
    .ryr_cell(203, 15, 2000),
    data = d_miss
  )
  testthat::expect_identical(out_miss$method_ratio_trend, "no_cropland")
  testthat::expect_identical(out_miss$method_ratio_cropland, "none")
  testthat::expect_true(is.na(out_miss$ratio_level))
  testthat::expect_true(is.na(out_miss$ratio_unbounded))

  # Zero cropland_ha in 2000 also produces no_cropland (never Inf from N / 0).
  d_zero <- .ryr_data()
  d_zero$cropland$cropland_ha[
    d_zero$cropland$polity_code == "ESP-1800-2025" &
      d_zero$cropland$year == 2000L
  ] <- 0
  out_zero <- whep::build_regime_yield_ratio(
    .ryr_cell(203, 15, 2000),
    data = d_zero
  )
  testthat::expect_identical(out_zero$method_ratio_trend, "no_cropland")
  testthat::expect_true(is.na(out_zero$ratio_level))
  testthat::expect_false(is.infinite(out_zero$ratio_unbounded))

  # Lineage label helper maps "anchor" to "shared_polity" and preserves others.
  testthat::expect_identical(
    whep:::.ryr_lineage_label(
      c("anchor", "predecessor", "sibling_interval", "aggregate")
    ),
    c("shared_polity", "predecessor", "sibling_interval", "aggregate")
  )
})

testthat::test_that("1:1 historical successor ISO3 resolves SPAM while multi-successor federations do not collapse", {
  avail <- c("GHA", "TZA", "RUS", "UKR", "ESP")
  res <- whep:::.ryr_polity_spam_iso3(
    c("ESP-1800-2025", "ASH-1800-1896", "BDK-1800-1890", "F228-1945-1991"),
    avail
  )
  # 1:1 historical continuations resolve to their single SPAM successor ISO3;
  # multi-successor USSR keeps unmapped "SUN" (not collapsed to RUS or UKR).
  testthat::expect_identical(res, c("ESP", "GHA", "TZA", "SUN"))
  testthat::expect_identical(
    whep:::.ryr_polity_spam_iso3("ASH-1800-1896", "ESP"),
    NA_character_
  )
})

testthat::test_that("Linum/Hemp dominance tie goes to fibre and missing world SPAM keeps spam_none", {
  d <- .ryr_data()
  # Exact country tie (50 t seed vs 50 t fibre) in Spain and exact world tie -> fibre ("ofib").
  d$faostat_production <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year, ~value,
    "ESP-1800-2025", 333L,            2010L, 50,
    "ESP-1800-2025", 771L,            2010L, 50
  )
  cells <- dplyr::bind_rows(
    .ryr_cell(203, 772, 2010),
    .ryr_cell(106, 772, 2010)
  )
  out <- whep::build_regime_yield_ratio(cells, data = d)
  esp <- out[out$polity_code == "ESP-1800-2025", ]
  ita <- out[out$polity_code == "ITA-1947-2025", ]
  testthat::expect_identical(esp$spam_crop_used, "ofib")
  testthat::expect_identical(esp$method_ratio_anchor, "spam_dominance_global")
  testthat::expect_identical(ita$spam_crop_used, "ofib")
  testthat::expect_identical(ita$method_ratio_anchor, "spam_dominance_world")

  # When world SPAM lacks the chosen dominant crop entirely, stamp stays "spam_none".
  d_no_ofib <- d
  d_no_ofib$spam <- dplyr::filter(d_no_ofib$spam, .data$spam_crop != "ofib")
  out_none <- whep::build_regime_yield_ratio(cells, data = d_no_ofib)
  testthat::expect_identical(
    out_none$method_ratio_anchor,
    c("spam_none", "spam_none")
  )
  testthat::expect_true(all(is.na(out_none$ratio_unbounded)))

  # Raw FAOSTAT production without "Production" element aborts loudly.
  bad_raw <- tibble::tribble(
    ~`Area Code`, ~`Item Code`, ~Element,         ~Year, ~Value,
    203L,         333L,         "Area harvested", 2010L, 100
  )
  testthat::expect_error(
    whep:::.ryr_dominance_tonnes(bad_raw),
    class = "rlang_error"
  )
})

testthat::test_that("cells rounding, deduplication, invalid diag areas, and anomaly guards behave cleanly", {
  d <- .ryr_data()
  # Unrounded duplicate keys collapse to 1 ratio row and sum area in diagnostic.
  dup_cells <- tibble::tribble(
    ~lon,     ~lat,    ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    -3.25001, 40.24999, "ESP-1800-2025", 15L,            2010L, 40,          20,
    -3.24999, 40.25001, "ESP-1800-2025", 15L,            2010L, 60,          30
  )
  out_dup <- whep::build_regime_yield_ratio(dup_cells, data = d)
  testthat::expect_identical(nrow(out_dup), 1L)
  testthat::expect_equal(out_dup$lon, -3.25)
  testthat::expect_equal(out_dup$lat, 40.25)
  align <- attr(out_dup, "lpjml_stand_alignment")$summary
  testthat::expect_equal(align$total_ha[align$regime == "rainfed"], 100)
  testthat::expect_equal(align$total_ha[align$regime == "irrigated"], 50)

  # Invalid (negative or non-finite) extra area columns fall back to key-only diagnostic without aborting.
  bad_area_cells <- dplyr::mutate(
    .ryr_cell(203, 15, 2010),
    rainfed_ha = -5,
    irrigated_ha = Inf
  )
  out_bad_area <- whep::build_regime_yield_ratio(bad_area_cells, data = d)
  testthat::expect_identical(nrow(out_bad_area), 1L)
  align_key <- attr(out_bad_area, "lpjml_stand_alignment")$summary
  testthat::expect_true(all(is.na(align_key$total_ha)))

  # NA in key columns aborts with whep_regime_yield_columns.
  na_cell <- dplyr::mutate(.ryr_cell(203, 15, 2010), year = NA_integer_)
  testthat::expect_error(
    whep::build_regime_yield_ratio(na_cell, data = d),
    class = "whep_regime_yield_columns"
  )

  # Empty lpjml_grid aborts with whep_regime_yield_lpjml.
  d_empty_grid <- d
  d_empty_grid$lpjml_grid <- d$lpjml_grid[0L, ]
  testthat::expect_error(
    whep::build_regime_yield_ratio(
      .ryr_cell(203, 15, 2010),
      data = d_empty_grid
    ),
    class = "whep_regime_yield_lpjml"
  )

  # Orphan cell_normal without lpjml_normal aborts with whep_regime_yield_lpjml.
  orphan <- tibble::tibble(
    in_lpjml = TRUE,
    cell_normal = 2,
    lpjml_normal = NA_real_,
    cell_ratio = 2,
    lpjml_method = "lpjml_band_harvest"
  )
  testthat::expect_error(
    whep:::.ryr_split_anomaly(orphan),
    class = "whep_regime_yield_lpjml"
  )

  # .ryr_read_lpjml_grid routes to pin when run_dir is NULL and to read_lpjml_npp otherwise.
  route <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    .lrg_run_dir_or_pin = function(run_dir) run_dir,
    .lrg_read_pin = function(years, include_others = TRUE) {
      route$last <- "pin"
      tibble::tibble(lon = c(-3.25, -3.25), lat = c(40.25, 40.25))
    },
    read_lpjml_npp = function(var, years, run_dir) {
      route$last <- paste0("npp:", var, ":", run_dir)
      tibble::tibble(lon = 2.25, lat = 46.25)
    },
    .package = "whep"
  )
  g_pin <- whep:::.ryr_read_lpjml_grid(NULL)
  testthat::expect_identical(route$last, "pin")
  testthat::expect_identical(nrow(g_pin), 1L)
  g_run <- whep:::.ryr_read_lpjml_grid("/fake/lpjml")
  testthat::expect_identical(route$last, "npp:harvestc:/fake/lpjml")
  testthat::expect_equal(g_run$lon, 2.25)
})

testthat::test_that("split_regime_yield enforces simultaneous ceiling+floor conservation, empty production, regional donor fallback, and legacy area_code", {
  # 1. Simultaneous ceiling + floor on one cell:
  # ar = 10, ai = 10, p = 100 (mean yield = 5), y_min = 4, y_max = 8, R = 10.
  # Ceiling clips R -> 4 (Y_i = 8, Y_r = 2 < 4); floor lowers R -> 1.5 (Y_r = 4, Y_i = 6 <= 8).
  prod_tight <- tibble::tibble(
    year = c(1961L:2000L, 1961L:2000L),
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    unit = c(rep("tonnes", 40L), rep("ha", 40L)),
    value = c(seq(4, 8, length.out = 40L), rep(1, 40L))
  )
  y_lo <- stats::quantile(seq(4, 8, length.out = 40L), 0.01, names = FALSE)
  y_hi <- stats::quantile(seq(4, 8, length.out = 40L), 0.99, names = FALSE)
  cell_both <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~production_t, ~rainfed_ha, ~irrigated_ha, ~ratio_unbounded,
    "ESP-1800-2025", 15L,             100,           10,          10,            10
  )
  out_both <- whep::split_regime_yield(cell_both, production = prod_tight)
  testthat::expect_identical(out_both$method_regime_bound, "clipped")
  testthat::expect_identical(out_both$method_rainfed_floor, "rainfed_floor")
  testthat::expect_equal(out_both$yield_rainfed, y_lo, tolerance = 1e-9)
  testthat::expect_lte(out_both$yield_irrigated, y_hi + 1e-9)
  testthat::expect_gte(out_both$ratio, 1)
  testthat::expect_equal(
    out_both$rainfed_ha *
      out_both$yield_rainfed +
      out_both$irrigated_ha * out_both$yield_irrigated,
    out_both$production_t,
    tolerance = 1e-12
  )

  # 2. Empty production or unmatched tonnes-only production gives no_bound with exact conservation.
  prod_empty <- prod_tight[0L, ]
  prod_tonnes_only <- dplyr::filter(prod_tight, .data$unit == "tonnes")
  for (p_in in list(prod_empty, prod_tonnes_only)) {
    out_nb <- whep::split_regime_yield(
      cell_both,
      bound = "region",
      production = p_in
    )
    testthat::expect_identical(out_nb$method_bound_source, "none")
    testthat::expect_identical(out_nb$method_regime_bound, "no_bound")
    testthat::expect_identical(out_nb$method_rainfed_floor, "no_bound")
    testthat::expect_true(is.na(out_nb$yield_max))
    testthat::expect_true(is.na(out_nb$yield_min))
    testthat::expect_equal(out_nb$ratio, 10)
    testthat::expect_equal(
      out_nb$rainfed_ha *
        out_nb$yield_rainfed +
        out_nb$irrigated_ha * out_nb$yield_irrigated,
      100,
      tolerance = 1e-12
    )
  }

  # 3. Regional donor fallback: forage item 638 in Mexico falls back to world donor pool.
  mex_forage <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~production_t, ~rainfed_ha, ~irrigated_ha, ~ratio_unbounded,
    "MEX-1848-2025", 638L,            500,           100,         50,            1000
  )
  out_reg_donor <- whep::split_regime_yield(
    mex_forage,
    bound = "region",
    production = .ryr_bound_production()
  )
  testthat::expect_identical(
    out_reg_donor$method_bound_source,
    "bound_via_spam_crop_global"
  )
  testthat::expect_equal(out_reg_donor$yield_max, .ryr_global_max())
  testthat::expect_equal(out_reg_donor$yield_min, .ryr_global_min())

  # 4. Legacy area_code cells match native polity_code output numerically.
  legacy_cell <- tibble::tibble(
    lon = -3.25,
    lat = 40.25,
    area_code = 203L,
    item_prod_code = 15L,
    year = 2010L
  )
  r_leg <- whep::build_regime_yield_ratio(legacy_cell, data = .ryr_data())
  r_nat <- .ryr_one(203, 15, 2010)
  testthat::expect_equal(
    r_leg$ratio_unbounded,
    r_nat$ratio_unbounded,
    tolerance = 1e-12
  )
  testthat::expect_identical(r_leg$polity_code, "ESP-1800-2025")

  sc_leg <- tibble::tribble(
    ~area_code, ~year, ~item_prod_code, ~production_t, ~rainfed_ha, ~irrigated_ha, ~ratio_unbounded,
    203L,       2010L, 15L,             500,           100,         50,            1.8
  )
  sc_nat <- dplyr::mutate(
    dplyr::select(sc_leg, -"area_code"),
    polity_code = "ESP-1800-2025"
  )
  sp_leg <- whep::split_regime_yield(
    sc_leg,
    "region",
    production = .ryr_bound_production()
  )
  sp_nat <- whep::split_regime_yield(
    sc_nat,
    "region",
    production = .ryr_bound_production()
  )
  testthat::expect_equal(sp_leg$ratio, sp_nat$ratio, tolerance = 1e-12)
  testthat::expect_equal(
    sp_leg$yield_rainfed,
    sp_nat$yield_rainfed,
    tolerance = 1e-12
  )
})

testthat::test_that(".ryr_item_split enforces uncovered_ratio = 'abort' on dual-regime gaps only", {
  prod <- .ryr_bound_production()
  ratio_tbl <- .ryr_one(203, 15, 2010)

  # Uncovered dual-regime row (item 56 absent from ratio_tbl) aborts under "abort"
  # and stays area-split under "area_split".
  cells_gap <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~production_t, ~rainfed_ha, ~irrigated_ha,
    -3.25, 40.25, "ESP-1800-2025", 15L,             2010L, 500,           100,         50,
    -3.25, 40.25, "ESP-1800-2025", 56L,             2010L, 200,           40,          20
  )
  testthat::expect_error(
    whep:::.ryr_item_split(
      cells_gap,
      ratio = ratio_tbl,
      production = prod,
      uncovered_ratio = "abort"
    ),
    class = "whep_regime_ratio_uncovered"
  )
  out_split <- whep:::.ryr_item_split(
    cells_gap,
    ratio = ratio_tbl,
    production = prod,
    uncovered_ratio = "area_split"
  )
  testthat::expect_identical(
    out_split$method_regime_split,
    c("yield_ratio", "no_ratio")
  )

  # A single-regime trivial row missing from ratio_tbl does NOT abort under "abort".
  cells_triv <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~production_t, ~rainfed_ha, ~irrigated_ha,
    -3.25, 40.25, "ESP-1800-2025", 15L,             2010L, 500,           100,         50,
    -3.25, 40.25, "ESP-1800-2025", 56L,             2010L, 200,           40,          0
  )
  out_ok <- whep:::.ryr_item_split(
    cells_triv,
    ratio = ratio_tbl,
    production = prod,
    uncovered_ratio = "abort"
  )
  testthat::expect_identical(
    out_ok$method_regime_split,
    c("yield_ratio", "trivial_rainfed_only")
  )
})

testthat::test_that("build_regime_yield_ratio and split_regime_yield propagate restricted access across all data slots and never mutate data.table inputs", {
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  c_base <- .ryr_cell(203, 15, 2010)
  d_base <- .ryr_data()

  for (slot in c(
    "fertilizer",
    "cropland",
    "lpjml",
    "lpjml_window",
    "faostat_production"
  )) {
    d_tag <- d_base
    d_tag[[slot]] <- whep::whep_carry_access(d_base[[slot]], tag)
    out_slot <- whep::build_regime_yield_ratio(c_base, data = d_tag)
    testthat::expect_identical(
      whep::whep_data_access(out_slot),
      "restricted",
      info = slot
    )
  }

  # data.table inputs remain immutable and outputs carry no .internal.selfref.
  dt_cells <- data.table::as.data.table(c_base)
  snap_c <- serialize(dt_cells, NULL)
  d_dt <- d_base
  d_dt$spam <- data.table::as.data.table(d_base$spam)
  snap_s <- serialize(d_dt$spam, NULL)
  out_dt <- whep::build_regime_yield_ratio(dt_cells, data = d_dt)
  testthat::expect_identical(serialize(dt_cells, NULL), snap_c)
  testthat::expect_identical(serialize(d_dt$spam, NULL), snap_s)
  testthat::expect_s3_class(out_dt, "tbl_df")
  testthat::expect_null(attr(out_dt, ".internal.selfref"))

  dt_sc <- data.table::as.data.table(.ryr_split_cells())
  dt_pr <- data.table::as.data.table(.ryr_bound_production())
  snap_sc <- serialize(dt_sc, NULL)
  snap_pr <- serialize(dt_pr, NULL)
  out_sp <- whep::split_regime_yield(dt_sc, production = dt_pr)
  testthat::expect_identical(serialize(dt_sc, NULL), snap_sc)
  testthat::expect_identical(serialize(dt_pr, NULL), snap_pr)
  testthat::expect_s3_class(out_sp, "tbl_df")
  testthat::expect_null(attr(out_sp, ".internal.selfref"))
})

testthat::test_that("build_regime_yield_ratio returns typed 0-row schema and preserves restricted provenance", {
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  c1 <- .ryr_cell(203, 15, 2010)
  d_base <- .ryr_data()
  ref <- whep::build_regime_yield_ratio(c1, data = d_base)

  c0 <- c1[0L, ]
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      rlang::abort("whep_read_file must not be called for 0-row cells")
    },
    get_arable_permanent_land = function(...) {
      rlang::abort("get_arable_permanent_land must not be called for 0-row")
    },
    .package = "whep"
  )
  out0 <- whep::build_regime_yield_ratio(c0)
  testthat::expect_s3_class(out0, "tbl_df")
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_identical(names(out0), names(ref))
  testthat::expect_identical(
    vapply(out0, typeof, character(1L)),
    vapply(ref, typeof, character(1L))
  )
  testthat::expect_identical(
    attr(out0, "lpjml_stand_alignment"),
    whep:::.ryr_align_empty()
  )
  testthat::expect_identical(whep::whep_data_access(out0), "unknown")

  # Legacy area_code 0-row input and data.table 0-row input also succeed cleanly.
  c0_leg <- tibble::tibble(
    lon = double(),
    lat = double(),
    area_code = integer(),
    item_prod_code = integer(),
    year = integer()
  )
  out0_leg <- whep::build_regime_yield_ratio(c0_leg)
  testthat::expect_identical(nrow(out0_leg), 0L)
  testthat::expect_identical(names(out0_leg), names(ref))

  dt0 <- data.table::as.data.table(c0)
  out0_dt <- whep::build_regime_yield_ratio(dt0)
  testthat::expect_s3_class(out0_dt, "tbl_df")
  testthat::expect_null(attr(out0_dt, ".internal.selfref"))

  # Restricted provenance carries from cells and from data on 0-row inputs.
  out0_rc <- whep::build_regime_yield_ratio(whep::whep_carry_access(c0, tag))
  testthat::expect_identical(whep::whep_data_access(out0_rc), "restricted")

  d_spam <- d_base
  d_spam$spam <- whep::whep_carry_access(d_base$spam, tag)
  out0_rd <- whep::build_regime_yield_ratio(c0, data = d_spam)
  testthat::expect_identical(whep::whep_data_access(out0_rd), "restricted")

  # Direct 0-row anchor and member helpers return typed 0-row tibbles.
  anc0 <- whep:::.ryr_anchor(
    tibble::tibble(polity_code = character(), item_prod_code = integer()),
    list()
  )
  testthat::expect_identical(nrow(anc0), 0L)
  testthat::expect_identical(
    names(anc0),
    c(
      "polity_code",
      "item_prod_code",
      "ratio_spam",
      "spam_crop_used",
      "method_ratio_anchor",
      "method_dominance"
    )
  )
  mem0 <- whep:::.ryr_members(tibble::tibble(spam_crop = character()), "\\+")
  testthat::expect_identical(nrow(mem0), 0L)
  testthat::expect_identical(typeof(mem0$member), "character")
})

testthat::test_that("split_regime_yield returns typed 0-row schema, handles unmapped items, and preserves provenance", {
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  prod <- .ryr_bound_production()
  sc1 <- .ryr_split_cells()[1L, ]
  ref_g <- whep::split_regime_yield(sc1, "global", production = prod)
  ref_r <- whep::split_regime_yield(sc1, "region", production = prod)
  sc0 <- sc1[0L, ]
  testthat::local_mocked_bindings(
    get_primary_production = function(...) {
      rlang::abort("get_primary_production must not be called for 0-row cells")
    },
    .package = "whep"
  )

  # Both bounds work offline without production and with production supplied.
  for (b in c("global", "region")) {
    ref <- if (b == "global") ref_g else ref_r
    out_null <- whep::split_regime_yield(sc0, bound = b)
    testthat::expect_s3_class(out_null, "tbl_df")
    testthat::expect_identical(nrow(out_null), 0L)
    testthat::expect_identical(names(out_null), names(ref))
    testthat::expect_identical(
      vapply(out_null, typeof, character(1L)),
      vapply(ref, typeof, character(1L))
    )

    out_pr <- whep::split_regime_yield(sc0, bound = b, production = prod)
    testthat::expect_identical(out_pr, out_null)
  }

  # Restricted provenance carries from cells and production on 0-row cells.
  out0_rc <- whep::split_regime_yield(
    whep::whep_carry_access(sc0, tag),
    production = prod
  )
  testthat::expect_identical(whep::whep_data_access(out0_rc), "restricted")

  out0_rp <- whep::split_regime_yield(
    sc0,
    production = whep::whep_carry_access(prod, tag)
  )
  testthat::expect_identical(whep::whep_data_access(out0_rp), "restricted")

  # 0-row keyed data.table input strips all DT attributes.
  dt0 <- data.table::as.data.table(sc0)
  data.table::setkeyv(dt0, "polity_code")
  out0_dt <- whep::split_regime_yield(dt0, production = prod)
  testthat::expect_s3_class(out0_dt, "tbl_df")
  testthat::expect_null(attr(out0_dt, ".internal.selfref"))
  testthat::expect_null(attr(out0_dt, "sorted"))

  # Non-empty unmapped item_prod_code no longer crashes in .ryr_bound_donors().
  sc_unmapped <- dplyr::mutate(sc1, item_prod_code = 999999L)
  out_unmapped <- whep::split_regime_yield(sc_unmapped, production = prod)
  testthat::expect_identical(out_unmapped$method_bound_source, "none")
  testthat::expect_identical(out_unmapped$method_regime_bound, "no_bound")
  testthat::expect_equal(
    out_unmapped$rainfed_ha *
      out_unmapped$yield_rainfed +
      out_unmapped$irrigated_ha * out_unmapped$yield_irrigated,
    out_unmapped$production_t,
    tolerance = 1e-12
  )
})

testthat::test_that("split_regime_yield rejects non-finite or < 1 inputs and conserves mass on extreme finite ratios", {
  prod <- .ryr_bound_production()
  base <- .ryr_split_cells()[1L, ]

  # Non-finite production/areas and non-finite or < 1 ratio_unbounded abort.
  bad_cases <- list(
    prod_inf = dplyr::mutate(base, production_t = Inf),
    rain_inf = dplyr::mutate(base, rainfed_ha = Inf),
    irr_inf = dplyr::mutate(base, irrigated_ha = Inf),
    prod_nan = dplyr::mutate(base, production_t = NaN),
    ratio_inf = dplyr::mutate(base, ratio_unbounded = Inf),
    ratio_ninf = dplyr::mutate(base, ratio_unbounded = -Inf),
    ratio_nan = dplyr::mutate(base, ratio_unbounded = NaN),
    ratio_lt1 = dplyr::mutate(base, ratio_unbounded = 0.5),
    ratio_zero = dplyr::mutate(base, ratio_unbounded = 0),
    ratio_neg = dplyr::mutate(base, ratio_unbounded = -2)
  )
  for (nm in names(bad_cases)) {
    testthat::expect_error(
      whep::split_regime_yield(bad_cases[[nm]], production = prod),
      class = "whep_regime_yield_columns",
      info = nm
    )
  }

  # All-NA logical ratio_unbounded remains valid (no_ratio).
  na_lgl <- dplyr::mutate(base, ratio_unbounded = NA)
  out_na <- whep::split_regime_yield(na_lgl, production = prod)
  testthat::expect_identical(out_na$method_regime_split, "no_ratio")

  # Huge valid finite ratio (1e308) clips ceiling accurately and conserves mass.
  prod_tight <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,
    2010L, "ESP-1800-2025", 15L,             "tonnes", 3000,
    2010L, "ESP-1800-2025", 15L,             "ha",     1000
  )
  huge_cell <- dplyr::mutate(base, ratio_unbounded = 1e308)
  out_huge <- whep::split_regime_yield(huge_cell, production = prod_tight)
  testthat::expect_identical(out_huge$method_regime_bound, "clipped_at_one")
  testthat::expect_identical(out_huge$method_rainfed_floor, "not_binding")
  testthat::expect_identical(out_huge$ratio, 1)
  testthat::expect_true(all(is.finite(c(
    out_huge$yield_rainfed,
    out_huge$yield_irrigated
  ))))
  testthat::expect_equal(
    out_huge$rainfed_ha *
      out_huge$yield_rainfed +
      out_huge$irrigated_ha * out_huge$yield_irrigated,
    out_huge$production_t,
    tolerance = 1e-12
  )

  # Huge finite ratio with no bounds still yields finite conserving yields.
  out_huge_nb <- whep::split_regime_yield(
    huge_cell,
    production = prod_tight[0L, ]
  )
  testthat::expect_true(all(is.finite(c(
    out_huge_nb$yield_rainfed,
    out_huge_nb$yield_irrigated
  ))))
  testthat::expect_equal(
    out_huge_nb$rainfed_ha *
      out_huge_nb$yield_rainfed +
      out_huge_nb$irrigated_ha * out_huge_nb$yield_irrigated,
    out_huge_nb$production_t,
    tolerance = 1e-12
  )
})

testthat::test_that(".ryr_item_split preserves restricted provenance from ratio, data, cells, and production", {
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  prod <- .ryr_bound_production()
  d_base <- .ryr_data()
  cells <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~production_t, ~rainfed_ha, ~irrigated_ha,
    -3.25, 40.25, "ESP-1800-2025", 15L,             2010L, 500,           100,         50
  )
  ratio_pub <- whep::build_regime_yield_ratio(cells, data = d_base)

  # Public inputs remain unmarked.
  out_pub <- whep:::.ryr_item_split(
    cells,
    ratio = ratio_pub,
    production = prod
  )
  testthat::expect_identical(whep::whep_data_access(out_pub), "unknown")

  # Restricted explicit `ratio` propagates.
  out_rr <- whep:::.ryr_item_split(
    cells,
    ratio = whep::whep_carry_access(ratio_pub, tag),
    production = prod
  )
  testthat::expect_identical(whep::whep_data_access(out_rr), "restricted")

  # Restricted `data` slot when `ratio = NULL` propagates.
  d_spam <- d_base
  d_spam$spam <- whep::whep_carry_access(d_base$spam, tag)
  out_rd <- whep:::.ryr_item_split(
    cells,
    ratio = NULL,
    production = prod,
    data = d_spam
  )
  testthat::expect_identical(whep::whep_data_access(out_rd), "restricted")

  # Restricted `cells` and restricted `production` propagate.
  out_rc <- whep:::.ryr_item_split(
    whep::whep_carry_access(cells, tag),
    ratio = ratio_pub,
    production = prod
  )
  testthat::expect_identical(whep::whep_data_access(out_rc), "restricted")

  out_rp <- whep:::.ryr_item_split(
    cells,
    ratio = ratio_pub,
    production = whep::whep_carry_access(prod, tag)
  )
  testthat::expect_identical(whep::whep_data_access(out_rp), "restricted")

  # 0-row cells with restricted ratio or data also preserve provenance.
  out0_rr <- whep:::.ryr_item_split(
    cells[0L, ],
    ratio = whep::whep_carry_access(ratio_pub, tag),
    production = prod
  )
  testthat::expect_identical(nrow(out0_rr), 0L)
  testthat::expect_identical(whep::whep_data_access(out0_rr), "restricted")

  out0_rd <- whep:::.ryr_item_split(
    cells[0L, ],
    ratio = NULL,
    production = prod,
    data = d_spam
  )
  testthat::expect_identical(nrow(out0_rd), 0L)
  testthat::expect_identical(whep::whep_data_access(out0_rd), "restricted")
})

testthat::test_that("single NA stand_frac in lpjml_window does not poison 30-year cell or country normals", {
  d_clean <- .ryr_data()
  cell2 <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year,
    -3.25, 40.25, "ESP-1800-2025", 15L,             2010L,
    -2.25, 40.25, "ESP-1800-2025", 15L,             2010L
  )
  d_clean$lpjml <- dplyr::bind_rows(
    d_clean$lpjml,
    .ryr_lpjml_row(-2.25, 40.25, 2010L, "temperate cereals", 100, 300, 0.1, 0.1)
  )
  d_clean$lpjml_grid <- dplyr::bind_rows(
    d_clean$lpjml_grid,
    tibble::tibble(lon = -2.25, lat = 40.25)
  )
  d_clean$lpjml_window <- dplyr::bind_rows(
    d_clean$lpjml_window,
    .ryr_lpjml_row(-2.25, 40.25, 2000L, "temperate cereals", 100, 300, 0.1, 0.1)
  )

  ref <- whep::build_regime_yield_ratio(cell2, data = d_clean)

  # A row with NA stand fractions in both regimes adds zero stand area and
  # keeps every ratio bit-exact identical to the clean baseline.
  d_both_na <- d_clean
  d_both_na$lpjml_window <- dplyr::bind_rows(
    d_clean$lpjml_window,
    .ryr_lpjml_row(
      -3.25,
      40.25,
      2005L,
      "temperate cereals",
      100,
      200,
      NA_real_,
      NA_real_
    )
  )
  out_both_na <- whep::build_regime_yield_ratio(cell2, data = d_both_na)
  testthat::expect_identical(out_both_na, ref)

  # One-sided NA stand_frac in sibling years (2005: f_r = 0.1, f_i = NA;
  # 2006: f_r = NA, f_i = 0.1) never poisons cell or country normals.
  # Cell 1 normal = 2, Cell 2 normal = 3, country normal = (0.2*200 + 0.1*300) /
  # (0.2*100 + 0.1*100) = 7/3 -> spatial = c(6/7, 9/7).
  d_one_na <- d_clean
  d_one_na$lpjml_window <- dplyr::bind_rows(
    d_clean$lpjml_window,
    .ryr_lpjml_row(
      -3.25,
      40.25,
      2005L,
      "temperate cereals",
      100,
      200,
      0.1,
      NA_real_
    ),
    .ryr_lpjml_row(
      -3.25,
      40.25,
      2006L,
      "temperate cereals",
      100,
      200,
      NA_real_,
      0.1
    )
  )
  out_one_na <- whep::build_regime_yield_ratio(cell2, data = d_one_na)
  testthat::expect_identical(nrow(out_one_na), 2L)
  testthat::expect_identical(
    out_one_na$method_ratio_spatial,
    c("lpjml", "lpjml")
  )
  testthat::expect_equal(
    out_one_na$ratio_spatial,
    c(6 / 7, 9 / 7),
    tolerance = 1e-12
  )
  testthat::expect_true(all(is.finite(out_one_na$ratio_unbounded)))
})
