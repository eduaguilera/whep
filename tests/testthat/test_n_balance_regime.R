# Tests for R/n_balance_regime.R: the rainfed/irrigated row split.

.regime_key <- c("lon", "lat", "polity_code", "item_cbs_code", "year")

.regime_rows <- function() {
  tibble::tribble(
    ~lon,  ~lat, ~polity_code,    ~item_cbs_code, ~year, ~synthetic, ~bnf, ~prod_n_t,
    0.25, 40.25, "ESP-1800-2025",           2511,  2010,        100,   10,        80,
    0.75, 40.25, "ESP-1800-2025",           2511,  2010,         50,    0,        20,
    1.25, 40.25, "ESP-1800-2025",           2514,  2010,         30,    6,        12
  )
}

.regime_shares <- function() {
  tibble::tribble(
    ~lon,  ~lat, ~polity_code,    ~item_cbs_code, ~year,
    ~irrigated_area_share, ~irrigated_yield_share,
    0.25, 40.25, "ESP-1800-2025",           2511,  2010, 0.2, 0.5,
    0.75, 40.25, "ESP-1800-2025",           2511,  2010, 0.0, 0.0
  )
}

testthat::test_that(".nb_split_regime conserves every split column", {
  testthat::skip_if_not_installed("pointblank")
  x <- .regime_rows()
  out <- whep:::.nb_split_regime(
    x,
    .regime_shares(),
    .regime_key,
    area_cols = "bnf",
    yield_cols = c("synthetic", "prod_n_t")
  )
  back <- out |>
    dplyr::summarise(
      dplyr::across(c("synthetic", "bnf", "prod_n_t"), sum),
      .by = dplyr::all_of(.regime_key)
    ) |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(back$synthetic, x$synthetic)
  testthat::expect_equal(back$bnf, x$bnf)
  testthat::expect_equal(back$prod_n_t, x$prod_n_t)
  pointblank::expect_col_vals_in_set(
    out,
    "water_regime",
    c("rainfed", "irrigated")
  )
})

testthat::test_that(".nb_split_regime weights yield and area columns apart", {
  out <- whep:::.nb_split_regime(
    .regime_rows(),
    .regime_shares(),
    .regime_key,
    area_cols = "bnf",
    yield_cols = c("synthetic", "prod_n_t")
  )
  irrigated <- out |>
    dplyr::filter(.data$lon == 0.25, .data$water_regime == "irrigated")
  testthat::expect_equal(irrigated$synthetic, 100 * 0.5)
  testthat::expect_equal(irrigated$prod_n_t, 80 * 0.5)
  testthat::expect_equal(irrigated$bnf, 10 * 0.2)
})

testthat::test_that(".nb_split_regime books a row with no share as rainfed", {
  out <- whep:::.nb_split_regime(
    .regime_rows(),
    .regime_shares(),
    .regime_key,
    area_cols = "bnf",
    yield_cols = c("synthetic", "prod_n_t")
  )
  unshared <- dplyr::filter(out, .data$item_cbs_code == 2514)
  testthat::expect_equal(
    unique(unshared$method_regime_split),
    "no_regime_share"
  )
  testthat::expect_equal(
    unshared$synthetic[unshared$water_regime == "rainfed"],
    30
  )
  testthat::expect_equal(
    unshared$synthetic[unshared$water_regime == "irrigated"],
    0
  )
  shared <- dplyr::filter(out, .data$item_cbs_code == 2511)
  testthat::expect_equal(
    unique(shared$method_regime_split),
    "regime_shares"
  )
})

testthat::test_that(".nb_split_regime aborts on a share outside [0, 1]", {
  shares <- dplyr::mutate(.regime_shares(), irrigated_yield_share = 1.2)
  testthat::expect_error(
    whep:::.nb_split_regime(
      .regime_rows(),
      shares,
      .regime_key,
      area_cols = "bnf",
      yield_cols = "synthetic"
    ),
    class = "whep_regime_share_range"
  )
})

.regime_share_data <- function() {
  npp <- tibble::tribble(
    ~lon,  ~lat, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~year,
    ~production_t, ~area_ha,
    0.25, 40.25, "ESP-1800-2025",              15,           2511,  2010, 100, 40,
    0.75, 40.25, "ESP-1800-2025",              15,           2511,  2010,   0, 10
  )
  areas <- tibble::tribble(
    ~lon,  ~lat, ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    0.25, 40.25, "ESP-1800-2025",              15,  2010,          60,           20,
    0.75, 40.25, "ESP-1800-2025",              15,  2010,           5,            5
  )
  ratio <- tibble::tribble(
    ~lon,  ~lat, ~polity_code,    ~item_prod_code, ~year, ~ratio_unbounded,
    0.25, 40.25, "ESP-1800-2025",              15,  2010,                2,
    0.75, 40.25, "ESP-1800-2025",              15,  2010,                2
  )
  # National yields spanning 1 to 11 t/ha, so neither bound binds at 2 or 4.
  production <- tidyr::expand_grid(
    year = 2000:2010,
    unit = c("tonnes", "ha")
  ) |>
    dplyr::mutate(
      polity_code = "ESP-1800-2025",
      item_prod_code = 15L,
      value = dplyr::if_else(.data$unit == "ha", 1, .data$year - 1999)
    )
  list(
    .npp_cache = npp,
    regime_areas = areas,
    regime_ratio = ratio,
    regime_production = production
  )
}

testthat::test_that(".nb_regime_shares turns the yield split into shares", {
  shares <- whep:::.nb_regime_shares(.regime_share_data(), .regime_key)
  first <- dplyr::filter(shares, .data$lon == 0.25)
  # 40 ha, 25% irrigated, R = 2: Y_r = 100 / (30 + 2 * 10) = 2, Y_i = 4, so
  # irrigated production is 10 * 4 = 40 of 100.
  testthat::expect_equal(first$irrigated_area_share, 0.25)
  testthat::expect_equal(first$irrigated_yield_share, 0.4)
  testthat::expect_equal(first$method_regime_share, "yield_ratio")
})

testthat::test_that(".nb_regime_shares falls back to area without production", {
  shares <- whep:::.nb_regime_shares(.regime_share_data(), .regime_key)
  second <- dplyr::filter(shares, .data$lon == 0.75)
  testthat::expect_equal(second$irrigated_area_share, 0.5)
  testthat::expect_equal(second$irrigated_yield_share, 0.5)
  testthat::expect_equal(second$method_regime_share, "area_no_production")
})

testthat::test_that(".nb_regime_shares returns NULL without an NPP table", {
  testthat::expect_null(whep:::.nb_regime_shares(list(), .regime_key))
})

testthat::test_that(".nb_split_regime aborts on a missing share column", {
  shares <- dplyr::select(.regime_shares(), -"irrigated_yield_share")
  testthat::expect_error(
    whep:::.nb_split_regime(
      .regime_rows(),
      shares,
      .regime_key,
      area_cols = "bnf"
    )
  )
})

testthat::test_that(".nb_check_split_rules aborts on a flow with no rule", {
  x <- dplyr::mutate(.regime_rows(), mystery_n_t = 1)
  testthat::expect_error(
    whep:::.nb_check_split_rules(x, .regime_key, c("synthetic", "bnf")),
    class = "whep_regime_split_rule"
  )
})

testthat::test_that(".nb_driver_key keeps water_regime only when drivers carry it", {
  key <- c(.regime_key, "water_regime")
  testthat::expect_equal(
    whep:::.nb_driver_key(key, tibble::tibble(lon = 1)),
    .regime_key
  )
  testthat::expect_equal(
    whep:::.nb_driver_key(key, tibble::tibble(water_regime = "rainfed")),
    key
  )
})

testthat::test_that(".nb_fresh_production converts dry matter to fresh weight", {
  npp <- tibble::tibble(item_prod_code = 15L, product_dm_t = 87, area_ha = 1)
  dm <- whep::whep_coef_table("bio_coefs") |>
    dplyr::filter(as.character(.data$item_prod_code) == "15") |>
    dplyr::pull("product_dm_kgfm")
  out <- whep:::.nb_fresh_production(npp)
  testthat::expect_equal(out$production_t, 87 / as.numeric(dm[[1]]))
})

testthat::test_that(".nb_regime_shares handles missing production and uncovered cells", {
  data <- .regime_share_data()
  # One cell-crop without a fresh-weight production, one outside the regime
  # layer: the first keeps an area share, the second gets no share at all.
  data$.npp_cache <- dplyr::bind_rows(
    data$.npp_cache,
    tibble::tribble(
      ~lon, ~lat, ~polity_code, ~item_prod_code, ~item_cbs_code, ~year,
      ~production_t, ~area_ha,
      1.25, 40.25, "ESP-1800-2025", 15, 2511, 2010, NA, 20,
      1.75, 40.25, "ESP-1800-2025", 15, 2511, 2010, 50, 20
    )
  )
  data$regime_areas <- dplyr::bind_rows(
    data$regime_areas,
    tibble::tribble(
      ~lon, ~lat, ~polity_code, ~item_prod_code, ~year, ~rainfed_ha,
      ~irrigated_ha,
      1.25, 40.25, "ESP-1800-2025", 15, 2010, 10, 10
    )
  )
  shares <- whep:::.nb_regime_shares(data, .regime_key)
  no_production <- dplyr::filter(shares, .data$lon == 1.25)
  testthat::expect_equal(no_production$irrigated_area_share, 0.5)
  testthat::expect_equal(no_production$irrigated_yield_share, 0.5)
  testthat::expect_equal(
    no_production$method_regime_share,
    "area_no_production"
  )
  testthat::expect_false(any(shares$lon == 1.75))
})

testthat::test_that(".nb_snap_share snaps only floating-point residue", {
  testthat::expect_equal(
    whep:::.nb_snap_share(c(1 + 2e-16, -1e-12, 0.4, 1.2, -0.1)),
    c(1, 0, 0.4, 1.2, -0.1)
  )
})

testthat::test_that(".nb_regime_shares counts an uncovered item as rainfed within its key", {
  data <- .regime_share_data()
  # A second production item under the same CBS item and cell, outside the
  # regime layer: its 40 ha and 100 t count as rainfed, halving the shares.
  data$.npp_cache <- dplyr::bind_rows(
    data$.npp_cache,
    tibble::tribble(
      ~lon, ~lat, ~polity_code, ~item_prod_code, ~item_cbs_code, ~year,
      ~production_t, ~area_ha,
      0.25, 40.25, "ESP-1800-2025", 44, 2511, 2010, 100, 40
    )
  )
  shares <- whep:::.nb_regime_shares(data, .regime_key)
  first <- dplyr::filter(shares, .data$lon == 0.25)
  testthat::expect_equal(first$irrigated_area_share, 10 / 80)
  testthat::expect_equal(first$irrigated_yield_share, 40 / 200)
})

testthat::test_that("the split carries how each row's shares were obtained", {
  shares <- dplyr::mutate(
    .regime_shares(),
    method_regime_share = c("yield_ratio", "area_no_production")
  )
  out <- whep:::.nb_split_regime(
    .regime_rows(),
    shares,
    .regime_key,
    area_cols = "bnf",
    yield_cols = "synthetic"
  )
  stamps <- dplyr::distinct(out, .data$lon, .data$method_regime_split)
  testthat::expect_equal(
    stamps$method_regime_split[order(stamps$lon)],
    c("yield_ratio", "area_no_production", "no_regime_share")
  )
  testthat::expect_false(rlang::has_name(out, "method_regime_share"))
})

# ---- Residue N returned to soil follows the yield share ---------------------

# The wide balance rows with every input column, so the totals can be
# recomputed after the split, and the long inputs they were pivoted from.
.regime_wide <- function() {
  tibble::tribble(
    ~lon,  ~lat, ~polity_code,    ~item_cbs_code, ~year, ~synthetic, ~recycling,
    ~bnf, ~prod_n_t, ~area_ha,
    0.25, 40.25, "ESP-1800-2025",           2511,  2010,        100,         40,
    10,        80,       50,
    0.75, 40.25, "ESP-1800-2025",           2511,  2010,         50,         20,
    0,        20,       30
  ) |>
    whep:::.nb_ensure_fert_cols() |>
    whep:::.nb_input_totals()
}

.regime_long <- function() {
  tibble::tribble(
    ~lon,  ~lat, ~polity_code,    ~item_cbs_code, ~year, ~fert_type,  ~n_input_t,
    0.25, 40.25, "ESP-1800-2025",           2511,  2010, "synthetic",        100,
    0.25, 40.25, "ESP-1800-2025",           2511,  2010, "recycling",         40,
    0.25, 40.25, "ESP-1800-2025",           2511,  2010, "bnf",               10,
    0.75, 40.25, "ESP-1800-2025",           2511,  2010, "synthetic",         50,
    0.75, 40.25, "ESP-1800-2025",           2511,  2010, "recycling",         20
  )
}

.regime_split_tables <- function() {
  whep:::.nb_split_tables(
    .regime_wide(),
    .regime_long(),
    .regime_shares(),
    .regime_key,
    "yield_split"
  )
}

testthat::test_that("with supplied shares, residue N follows the yield share, stamped", {
  # Shares supplied as a table carry no production item, so no part can be
  # re-evaluated: the residue terms follow the production share and say so.
  out <- .regime_split_tables()
  testthat::expect_identical(
    unique(out$x$method_residue_regime),
    "yield_share"
  )
  wide <- dplyr::filter(out$x, .data$lon == 0.25)
  irrigated <- wide[wide$water_regime == "irrigated", ]
  # Yield share 0.5, area share 0.2 at this key.
  testthat::expect_equal(irrigated$recycling, 40 * 0.5)
  testthat::expect_equal(irrigated$synthetic, 100 * 0.5)
  testthat::expect_equal(irrigated$bnf, 10 * 0.2)
  testthat::expect_equal(irrigated$area_ha, 50 * 0.2)
  # The N2O input total carries the recycling term, so it is recomputed from
  # the split columns.
  testthat::expect_equal(irrigated$n_input_for_n2o_t, 100 * 0.5 + 40 * 0.5)
  long <- dplyr::filter(
    out$n_inputs,
    .data$lon == 0.25,
    .data$water_regime == "irrigated"
  )
  testthat::expect_equal(
    long$n_input_t[long$fert_type == "recycling"],
    40 * 0.5
  )
  testthat::expect_equal(long$n_input_t[long$fert_type == "bnf"], 10 * 0.2)
  testthat::expect_true("recycling" %in% whep:::.nb_regime_residue_cols())
  testthat::expect_false("recycling" %in% whep:::.nb_regime_yield_cols())
  testthat::expect_false("recycling" %in% whep:::.nb_regime_area_cols())
})

testthat::test_that("every split column sums back over water_regime", {
  testthat::skip_if_not_installed("pointblank")
  out <- .regime_split_tables()
  wide <- .regime_wide()
  value_cols <- setdiff(
    names(wide)[purrr::map_lgl(wide, is.numeric)],
    .regime_key
  )
  back <- out$x |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(value_cols), sum),
      .by = dplyr::all_of(.regime_key)
    ) |>
    dplyr::arrange(.data$lon)
  for (col in value_cols) {
    testthat::expect_equal(back[[col]], wide[[col]], tolerance = 1e-12)
  }
  long_back <- out$n_inputs |>
    dplyr::summarise(
      n_input_t = sum(.data$n_input_t),
      .by = dplyr::all_of(c(.regime_key, "fert_type"))
    )
  joined <- dplyr::inner_join(
    .regime_long(),
    long_back,
    by = c(.regime_key, "fert_type"),
    suffix = c("", "_split")
  )
  testthat::expect_identical(nrow(joined), nrow(.regime_long()))
  testthat::expect_equal(joined$n_input_t_split, joined$n_input_t)
  pointblank::expect_col_vals_in_set(
    out$n_inputs,
    "water_regime",
    c("rainfed", "irrigated")
  )
})

# ---- Residue terms re-evaluated at each part's yield -------------------------

# Two crops in one Spanish cell in 2010, each with its NPP computed by the
# package's own chain at its mean yield: maize (item 56, CBS 2514) at 6 t/ha,
# half irrigated with R = 1.5, and wheat (item 15, CBS 2511) at 4 t/ha, a
# quarter irrigated with R = 1.8. Neither yield bound of .rs_production()
# binds at these yields.
.regime_crops <- function() {
  tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_prod_code, ~item_cbs_code, ~year,
    ~production_t, ~area_ha, ~irrigated_share, ~ratio,
    0.25, 40.25, "ESP-1800-2025", "56", 2514L, 2010L, 600, 100, 0.5, 1.5,
    0.25, 40.25, "ESP-1800-2025", "15", 2511L, 2010L, 160, 40, 0.25, 1.8
  )
}

.regime_with_regions <- function(x) {
  regions <- whep:::.sci_crop_regions() |>
    dplyr::filter(.data$area_code == 203L) |>
    dplyr::transmute(
      polity_code = "ESP-1800-2025",
      .data$region_krausmann,
      .data$region_hanpp,
      .data$region_un_sub
    )
  dplyr::left_join(x, regions, by = "polity_code")
}

# The crop rows through the NPP chain, at the mean yield (no regime term).
.regime_npp_input <- function() {
  .regime_crops() |>
    dplyr::select(-"irrigated_share", -"ratio") |>
    .regime_with_regions() |>
    whep:::.sci_crop_npp() |>
    whep::calculate_npp_carbon_nitrogen()
}

.regime_residue_data <- function() {
  crops <- .regime_crops()
  npp <- .regime_npp_input()
  cells <- dplyr::transmute(
    crops,
    lon = .data$lon,
    lat = .data$lat,
    polity_code = .data$polity_code,
    item_prod_code = as.integer(.data$item_prod_code),
    year = .data$year
  )
  data <- list(
    npp_n_input = npp,
    residue_destiny_input = npp,
    regime_areas = dplyr::mutate(
      cells,
      irrigated_ha = crops$area_ha * crops$irrigated_share,
      rainfed_ha = crops$area_ha - .data$irrigated_ha
    ),
    regime_ratio = dplyr::mutate(cells, ratio_unbounded = crops$ratio),
    regime_production = .rs_production()
  )
  data$.npp_cache <- whep:::.n_balance_npp(data)
  data
}

# Long inputs: the recycling term the balance builds, plus a synthetic and a
# BNF row per crop, so yield-, area- and residue-split columns all occur.
.regime_residue_inputs <- function(data) {
  dplyr::bind_rows(
    whep:::.n_inputs_recycling(data),
    tibble::tribble(
      ~lon, ~lat, ~polity_code, ~item_cbs_code, ~year, ~fert_type, ~n_input_t,
      0.25, 40.25, "ESP-1800-2025", 2514L, 2010L, "synthetic", 15,
      0.25, 40.25, "ESP-1800-2025", 2514L, 2010L, "bnf", 2,
      0.25, 40.25, "ESP-1800-2025", 2511L, 2010L, "synthetic", 6,
      0.25, 40.25, "ESP-1800-2025", 2511L, 2010L, "bnf", 1
    )
  )
}

.regime_split_residue <- function(method = "yield_split") {
  data <- .regime_residue_data()
  n_inputs <- .regime_residue_inputs(data)
  whep:::.nb_split_balance(n_inputs, data, .regime_key, "grid", method)
}

# Each part through the same chain, written out in absolute form: its own
# area, its own production at its own yield, and its water regime, so the
# model's irrigation terms apply to the irrigated part. Then the residue
# destinies and the C/N partition, as the balance applies them: the
# package's default bedding rule (Wirsenius), or, given `bedding_fraction`,
# that share of the recovered non-feed residue bedded.
.regime_parts_by_hand <- function(bedding_fraction = NULL) {
  crops <- dplyr::mutate(
    .regime_crops(),
    yield_mean = .data$production_t / .data$area_ha,
    yield_rainfed = .data$yield_mean /
      (1 + .data$irrigated_share * (.data$ratio - 1))
  )
  dplyr::bind_rows(
    dplyr::mutate(
      crops,
      water_regime = "Rainfed",
      part_area = .data$area_ha * (1 - .data$irrigated_share),
      part_yield = .data$yield_rainfed
    ),
    dplyr::mutate(
      crops,
      water_regime = "Irrigated",
      part_area = .data$area_ha * .data$irrigated_share,
      part_yield = .data$ratio * .data$yield_rainfed
    )
  ) |>
    dplyr::mutate(
      production_t = .data$part_area * .data$part_yield,
      area_ha = .data$part_area
    ) |>
    dplyr::select(-"irrigated_share", -"ratio") |>
    .regime_with_regions() |>
    whep:::.sci_crop_npp() |>
    whep::calculate_residue_destinies(
      bedding = if (is.null(bedding_fraction)) "wirsenius" else "fraction",
      bedding_fraction = bedding_fraction %||% 0
    ) |>
    whep::calculate_npp_carbon_nitrogen() |>
    dplyr::mutate(
      water_regime = stringr::str_to_lower(.data$water_regime),
      n_per_dm = .data$residue_n_t / .data$residue_dm_t,
      recycling = .data$root_n_t + .data$residue_soil_n_t,
      used_residue_n_t = .data$residue_feed_dm_t * .data$n_per_dm,
      bedding_residue_n_t = .data$residue_bedding_dm_t * .data$n_per_dm,
      burnt_residue_n_t = .data$residue_burn_dm_t * .data$n_per_dm
    )
}

.regime_residue_cols <- c(
  "recycling",
  "used_residue_n_t",
  "bedding_residue_n_t",
  "burnt_residue_n_t"
)

testthat::test_that("each part keeps the crop's production", {
  hand <- .regime_parts_by_hand()
  back <- hand |>
    dplyr::summarise(
      production_t = sum(.data$production_t),
      .by = "item_prod_code"
    )
  crops <- .regime_crops()
  testthat::expect_equal(
    back$production_t[match(crops$item_prod_code, back$item_prod_code)],
    crops$production_t,
    tolerance = 1e-12
  )
  # The bounded ratio is the unbounded one here, so the hand split is the
  # balance's split.
  items <- whep:::.nb_regime_items(.regime_residue_data())
  testthat::expect_equal(
    items$ratio[match(as.integer(crops$item_prod_code), items$item_prod_code)],
    crops$ratio
  )
})

testthat::test_that("recycling and the residue removals of each part are the model at its yield", {
  split <- .regime_split_residue()
  hand <- .regime_parts_by_hand()
  joined <- split$x |>
    dplyr::inner_join(
      dplyr::select(
        hand,
        "item_cbs_code",
        "water_regime",
        dplyr::all_of(.regime_residue_cols)
      ),
      by = c("item_cbs_code", "water_regime"),
      suffix = c("", "_hand")
    )
  testthat::expect_identical(nrow(joined), 4L)
  for (col in .regime_residue_cols) {
    testthat::expect_equal(
      joined[[col]],
      joined[[paste0(col, "_hand")]],
      tolerance = 1e-10
    )
  }
  # Not vacuous: the removals are non-zero, and the irrigated maize part
  # recycles less per hectare, against its rainfed part, than its yield
  # ratio of 1.5 would give it.
  testthat::expect_true(all(joined$used_residue_n_t > 0))
  testthat::expect_true(all(joined$burnt_residue_n_t > 0))
  maize <- joined[joined$item_cbs_code == 2514L, ]
  per_ha <- maize$recycling / maize$area_ha
  testthat::expect_lt(
    per_ha[maize$water_regime == "irrigated"] /
      per_ha[maize$water_regime == "rainfed"],
    1.5
  )
  # The long recycling rows the losses read carry the same split.
  long <- split$n_inputs |>
    dplyr::filter(.data$fert_type == "recycling") |>
    dplyr::summarise(
      n_input_t = sum(.data$n_input_t),
      .by = c("item_cbs_code", "water_regime")
    ) |>
    dplyr::inner_join(
      dplyr::select(split$x, "item_cbs_code", "water_regime", "recycling"),
      by = c("item_cbs_code", "water_regime")
    )
  testthat::expect_identical(nrow(long), 4L)
  testthat::expect_equal(long$n_input_t, long$recycling, tolerance = 1e-12)
  # How each part's residue terms were set.
  stamps <- split$x[order(split$x$item_cbs_code, split$x$water_regime), ]
  testthat::expect_identical(
    stamps$method_residue_regime,
    rep(c("part_yield_irrigation_terms", "part_yield"), 2)
  )
})

testthat::test_that("every balance column sums over water_regime to the part evaluation (residue terms) or the unsplit balance (all else)", {
  split <- .regime_split_residue()
  data <- .regime_residue_data()
  unsplit <- whep:::.nb_inputs(.regime_residue_inputs(data), .regime_key) |>
    whep:::.nb_outputs(data, .regime_key)
  # The totals the part evaluation implies: the unsplit balance with its
  # residue terms replaced by their sum over the parts, and the input totals
  # that read them recomputed.
  parts_sum <- .regime_parts_by_hand() |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(.regime_residue_cols), sum),
      .by = "item_cbs_code"
    )
  expected <- unsplit |>
    dplyr::select(-dplyr::all_of(.regime_residue_cols)) |>
    dplyr::left_join(parts_sum, by = "item_cbs_code") |>
    whep:::.nb_input_totals() |>
    dplyr::arrange(.data$item_cbs_code)
  value_cols <- setdiff(
    names(expected)[purrr::map_lgl(expected, is.numeric)],
    .regime_key
  )
  back <- split$x |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(value_cols), sum),
      .by = dplyr::all_of(.regime_key)
    ) |>
    dplyr::arrange(.data$item_cbs_code)
  testthat::expect_identical(nrow(back), nrow(expected))
  for (col in value_cols) {
    testthat::expect_equal(back[[col]], expected[[col]], tolerance = 1e-10)
  }
  # The residue terms are the ones that moved: the irrigation terms take
  # residue and root off the irrigated part.
  base <- dplyr::arrange(unsplit, .data$item_cbs_code)
  testthat::expect_true(all(back$recycling < base$recycling))
})

testthat::test_that("with the irrigation terms neutral, the parts' residue N sums to the unsplit crop's", {
  .rs_neutral_irrigation()
  split <- .regime_split_residue()
  data <- .regime_residue_data()
  unsplit <- whep:::.nb_inputs(.regime_residue_inputs(data), .regime_key) |>
    whep:::.nb_outputs(data, .regime_key) |>
    dplyr::arrange(.data$item_cbs_code)
  back <- split$x |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(.regime_residue_cols), sum),
      .by = dplyr::all_of(.regime_key)
    ) |>
    dplyr::arrange(.data$item_cbs_code)
  for (col in .regime_residue_cols) {
    # Bedding is zero at the default bedding fraction; zero must stay zero.
    rel <- abs(back[[col]] - unsplit[[col]]) /
      pmax(abs(unsplit[[col]]), .Machine$double.xmin)
    testthat::expect_lt(max(rel), 1e-10)
  }
  testthat::expect_gt(sum(back$used_residue_n_t), 0)
  # Not vacuous: the irrigated hectare still carries more than the rainfed.
  maize <- split$x[split$x$item_cbs_code == 2514L, ]
  per_ha <- maize$recycling / maize$area_ha
  testthat::expect_gt(
    per_ha[maize$water_regime == "irrigated"],
    per_ha[maize$water_regime == "rainfed"]
  )
})

# Part weights for the first key of .regime_wide() only.
.regime_first_key_weights <- function() {
  tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~year,
    ~.rw_recycling_rainfed, ~.rw_recycling_irrigated,
    ~.rw_stamp_rainfed, ~.rw_stamp_irrigated,
    0.25, 40.25, "ESP-1800-2025", 2511, 2010, 0.4, 0.5,
    "part_yield", "part_yield_irrigation_terms"
  )
}

.regime_split_recycling <- function(x, weights) {
  whep:::.nb_split_regime(
    x,
    .regime_shares(),
    .regime_key,
    area_cols = character(),
    residue = list(
      cols = c(recycling = "recycling"),
      weights = weights,
      stamp = "yield_share"
    )
  )
}

testthat::test_that("a non-zero residue term with no part weight aborts", {
  # The second key recycles 20 t N but the part weights stop at the first:
  # the two tables the weights and the balance are built from disagree, and
  # no share stands in for the missing part evaluation.
  x <- dplyr::select(.regime_wide(), dplyr::all_of(.regime_key), "recycling")
  testthat::expect_identical(x$recycling[x$lon == 0.75], 20)
  err <- testthat::expect_error(
    .regime_split_recycling(x, .regime_first_key_weights()),
    class = "whep_regime_residue_weight"
  )
  # The message names the count and the key.
  msg <- gsub("\\s+", " ", conditionMessage(err))
  testthat::expect_match(msg, "1 row carries residue N", fixed = TRUE)
  testthat::expect_match(
    msg,
    "0.75/40.25/ESP-1800-2025/2511/2010",
    fixed = TRUE
  )
})

testthat::test_that("a zero residue term with no part weight stays zero and passes", {
  x <- dplyr::select(.regime_wide(), dplyr::all_of(.regime_key), "recycling")
  x$recycling[x$lon == 0.75] <- 0
  out <- .regime_split_recycling(x, .regime_first_key_weights())
  first <- out[out$lon == 0.25, ]
  testthat::expect_equal(
    first$recycling[order(first$water_regime)],
    40 * c(0.5, 0.4)
  )
  testthat::expect_identical(
    first$method_residue_regime[order(first$water_regime)],
    c("part_yield_irrigation_terms", "part_yield")
  )
  second <- out[out$lon == 0.75, ]
  testthat::expect_identical(second$recycling, c(0, 0))
  testthat::expect_true(all(is.na(second$method_residue_regime)))
  testthat::expect_false(any(startsWith(names(out), ".rw_")))
})

testthat::test_that("area_split keeps the crop's residue per hectare on both parts", {
  split <- .regime_split_residue("area_split")
  testthat::expect_identical(
    unique(split$x$method_residue_regime),
    "crop_density"
  )
  maize <- split$x[split$x$item_cbs_code == 2514L, ]
  per_ha <- maize$recycling / maize$area_ha
  testthat::expect_equal(per_ha[1], per_ha[2], tolerance = 1e-12)
})

# The residue fixture with a bedding share, its NPP cache rebuilt on it: the
# recycled residue is what the destiny split leaves on the field, so it moves
# with the bedding share too.
.regime_bedded_data <- function(fraction = 0.3) {
  data <- .regime_residue_data()
  data$.npp_cache <- NULL
  data$residue_bedding <- "fraction"
  data$residue_bedding_fraction <- fraction
  data$.npp_cache <- whep:::.n_balance_npp(data)
  data
}

testthat::test_that("the manure brings back the bedding the regime parts remove", {
  data <- .regime_bedded_data()
  attached <- whep:::.nb_attach_regime_layer(
    data,
    .regime_key,
    "grid",
    "yield_split"
  )
  split <- whep:::.nb_split_balance(
    .regime_residue_inputs(attached),
    attached,
    .regime_key,
    "grid",
    "yield_split"
  )
  parts_bedding <- sum(split$x$bedding_residue_n_t)
  returned <- whep:::.ni_manure_bedding(attached)
  testthat::expect_equal(
    sum(returned$bedding_n_t),
    parts_bedding,
    tolerance = 1e-10
  )
  # Not vacuous: the irrigation terms take bedding off the irrigated parts,
  # so the parts' bedding is below the unsplit bedding, which is what the
  # manure input would return without the factors.
  unsplit <- whep:::.ni_manure_bedding(data)
  testthat::expect_lt(parts_bedding, sum(unsplit$bedding_n_t))
  # The split reuses the layer it was handed, which is the one it would build.
  testthat::expect_identical(
    attached$.regime_layer,
    whep:::.nb_regime_layer(data, .regime_key, "yield_split")
  )
})

testthat::test_that("the parts' residue N stays and leaves in full", {
  # Per part, the soil-returned residue N plus the used, bedded and burnt
  # residue N is the part's gross residue N, so the parts' four residue
  # destinies sum to the gross residue N of the parts' own evaluation.
  hand <- .regime_parts_by_hand(0.3)
  testthat::expect_true(all(hand$bedding_residue_n_t > 0))
  testthat::expect_equal(
    hand$residue_soil_n_t +
      hand$used_residue_n_t +
      hand$bedding_residue_n_t +
      hand$burnt_residue_n_t,
    hand$residue_n_t,
    tolerance = 1e-10
  )
  split <- whep:::.nb_split_balance(
    .regime_residue_inputs(.regime_bedded_data()),
    .regime_bedded_data(),
    .regime_key,
    "grid",
    "yield_split"
  )
  testthat::expect_equal(
    sum(split$x$recycling) +
      sum(split$x$used_residue_n_t) +
      sum(split$x$bedding_residue_n_t) +
      sum(split$x$burnt_residue_n_t),
    sum(hand$root_n_t + hand$residue_n_t),
    tolerance = 1e-10
  )
})

testthat::test_that("an unbedded or unsplit balance attaches no regime layer", {
  data <- .regime_residue_data()
  testthat::expect_identical(
    whep:::.nb_attach_regime_layer(data, .regime_key, "grid", "yield_split"),
    data
  )
  bedded <- .regime_bedded_data()
  for (method in c("area_split", "none")) {
    testthat::expect_identical(
      whep:::.nb_attach_regime_layer(bedded, .regime_key, "grid", method),
      bedded
    )
  }
  supplied <- bedded
  supplied$n_inputs <- .regime_residue_inputs(bedded)
  testthat::expect_identical(
    whep:::.nb_attach_regime_layer(
      supplied,
      .regime_key,
      "grid",
      "yield_split"
    ),
    supplied
  )
})

testthat::test_that("the balance hands its manure input the parts' bedding", {
  data <- .regime_bedded_data()
  data$.npp_cache <- NULL
  captured <- NULL
  testthat::local_mocked_bindings(
    build_n_inputs = function(..., data) {
      captured <<- data
      rlang::abort("captured", class = "test_captured_inputs")
    },
    .package = "whep"
  )
  testthat::expect_error(
    whep::build_nitrogen_balance(
      methods = list(nh3 = "ipcc", leaching = "ipcc_fracleach"),
      resolution = "grid",
      data = data
    ),
    class = "test_captured_inputs"
  )
  testthat::expect_false(is.null(captured$.regime_bedding_factors))
  expected <- .regime_bedded_data() |>
    whep:::.nb_attach_regime_layer(.regime_key, "grid", "yield_split")
  testthat::expect_equal(
    whep:::.ni_manure_bedding(captured),
    whep:::.ni_manure_bedding(expected)
  )
})

testthat::test_that("n_balance_regime helpers run natively on polity_code with parity", {
  # Split conservation on pure polity_code tables.
  split_pol <- whep:::.nb_split_regime(
    .regime_rows(),
    .regime_shares(),
    .regime_key,
    area_cols = "bnf",
    yield_cols = c("synthetic", "prod_n_t")
  )
  testthat::expect_true("polity_code" %in% names(split_pol))
  testthat::expect_false("area_code" %in% names(split_pol))

  # .nb_regime_cells() joins pure polity_code NPP + regime_areas (and resolves
  # legacy area_code regime_areas at Boundary 1 when NPP is polity_code).
  d_pol <- .regime_share_data()
  cells_pol <- whep:::.nb_regime_cells(d_pol)
  testthat::expect_true("polity_code" %in% names(cells_pol))
  testthat::expect_false("area_code" %in% names(cells_pol))

  d_mixed <- list(
    .npp_cache = d_pol$.npp_cache,
    regime_areas = d_pol$regime_areas |>
      dplyr::mutate(area_code = 203L) |>
      dplyr::select(-"polity_code")
  )
  cells_mixed <- whep:::.nb_regime_cells(d_mixed)
  testthat::expect_equal(cells_mixed$irrigated_ha, cells_pol$irrigated_ha)
  testthat::expect_equal(cells_mixed$rainfed_ha, cells_pol$rainfed_ha)

  # Default key helpers use polity_code natively.
  testthat::expect_true("polity_code" %in% whep:::.nb_regime_item_key())
  testthat::expect_false("area_code" %in% whep:::.nb_regime_item_key())
  testthat::expect_true("polity_code" %in% whep:::.nb_residue_item_key())
  testthat::expect_false("area_code" %in% whep:::.nb_residue_item_key())
})

testthat::test_that(".nb_split_tables splits only downstream loss columns on n_inputs (whep#1832)", {
  wide <- .regime_wide() |>
    dplyr::mutate(
      method_synthetic = "coello",
      method_deposition = "hani"
    )
  long <- .regime_long() |>
    dplyr::mutate(
      method_recycling_n = "residue_soil_returned",
      method_synthetic = "coello",
      method_deposition = "hani",
      method_human_population = "total_population",
      method_unsupported = "abort",
      method_unattributed = "cropland_area",
      reporting_polity_name = "Spain",
      excreta_cpp_share = dplyr::if_else(
        .data$fert_type == "bnf",
        0.8,
        NA_real_
      ),
      method_excreta_species = dplyr::if_else(
        .data$fert_type == "bnf",
        "engine_livestock_category",
        NA_character_
      )
    )

  out <- whep:::.nb_split_tables(
    wide,
    long,
    .regime_shares(),
    .regime_key,
    "yield_split"
  )

  # Wide balance output keeps its provenance/method columns.
  testthat::expect_true(all(
    c("method_synthetic", "method_deposition", "method_regime_split") %in%
      names(out$x)
  ))
  # Long inputs handed to drivers/losses keep only the columns they read.
  expected_cols <- c(
    .regime_key,
    "fert_type",
    "n_input_t",
    "excreta_cpp_share",
    "method_excreta_species",
    "water_regime"
  )
  testthat::expect_setequal(names(out$n_inputs), expected_cols)
  testthat::expect_false("method_synthetic" %in% names(out$n_inputs))
  testthat::expect_false("method_regime_split" %in% names(out$n_inputs))
  testthat::expect_false("reporting_polity_name" %in% names(out$n_inputs))
  testthat::expect_equal(
    sum(out$n_inputs$n_input_t),
    sum(long$n_input_t),
    tolerance = 1e-12
  )
})

testthat::test_that(".nb_regime_items strips .cb_extracts and scopes regime_production (whep#1832)", {
  d <- .regime_share_data()
  prod <- dplyr::bind_rows(
    dplyr::mutate(.rs_production(), year = 1950L),
    .rs_production(),
    dplyr::mutate(.rs_production(), unit = "heads")
  ) |>
    dplyr::mutate(extra_meta = "unused_wide_text")
  attr(prod, ".cb_extracts") <- list(blob = seq_len(100L))
  d$regime_production <- prod

  seen <- NULL
  real_split <- whep::split_regime_yield
  testthat::local_mocked_bindings(
    split_regime_yield = function(cells, bound = "global", production = NULL) {
      seen <<- production
      real_split(cells, bound = bound, production = production)
    },
    .package = "whep"
  )

  out <- whep:::.nb_regime_items(d)
  testthat::expect_gt(nrow(out), 0L)
  testthat::expect_null(attr(seen, ".cb_extracts"))
  testthat::expect_true(all(seen$year %in% 1961:2023))
  testthat::expect_true(all(seen$unit %in% c("tonnes", "ha")))
  testthat::expect_false("extra_meta" %in% names(seen))

  # Same when data$regime_production is NULL (default get_primary_production).
  seen <- NULL
  d$regime_production <- NULL
  testthat::local_mocked_bindings(
    get_primary_production = function(years = NULL, example = FALSE) {
      res <- dplyr::filter(prod, .data$year %in% years)
      attr(res, ".cb_extracts") <- list(blob = seq_len(100L))
      res
    },
    .package = "whep"
  )
  out_default <- whep:::.nb_regime_items(d)
  testthat::expect_equal(out_default$ratio, out$ratio, tolerance = 1e-12)
  testthat::expect_null(attr(seen, ".cb_extracts"))
  testthat::expect_true(all(seen$year %in% 1961:2023))
  testthat::expect_true(all(seen$unit %in% c("tonnes", "ha")))
  testthat::expect_false("extra_meta" %in% names(seen))
})

testthat::test_that(".nb_regime_cells works on polity-only polycell_support and prefers cell_polity (whep#1811)", {
  d <- .regime_share_data()
  d$regime_areas <- NULL
  d$country_grid <- NULL

  poly_support <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    0.25, 40.25, "ESP-1800-2025", 1800L,       2025L,     3000,          3000,
    0.75, 40.25, "ESP-1800-2025", 1800L,       2025L,     3000,          3000
  )
  seen_grid <- NULL
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) poly_support,
    .sci_engine_crops = function(years, country_grid, inputs = NULL) {
      seen_grid <<- country_grid
      .regime_share_data()$regime_areas
    },
    .package = "whep"
  )

  cells <- whep:::.nb_regime_cells(d)
  testthat::expect_true("polity_code" %in% names(seen_grid))
  testthat::expect_false("area_code" %in% names(seen_grid))
  testthat::expect_gt(nrow(cells), 0L)
  testthat::expect_equal(
    cells$irrigated_ha,
    whep:::.nb_regime_cells(.regime_share_data())$irrigated_ha,
    tolerance = 1e-12
  )

  # When a year-aware cell_polity for a historical polity (not in 2015) is
  # supplied, .nb_regime_cells() passes it instead of static 2015 support.
  seen_hist <- NULL
  hist_npp <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~item_cbs_code, ~year, ~production_t, ~area_ha,
    37.25, 55.75, "F228-1945-1991", 15L,            2511L,          1961L, 200,           100
  )
  hist_cp <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,     ~year, ~polity_frac,
    37.25, 55.75, "F228-1945-1991", 1961L, 1
  )
  testthat::local_mocked_bindings(
    .sci_engine_crops = function(years, country_grid, inputs = NULL) {
      seen_hist <<- country_grid
      tibble::tribble(
        ~lon,  ~lat,  ~polity_code,     ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
        37.25, 55.75, "F228-1945-1991", 15L,             1961L, 60,          40
      )
    },
    .package = "whep"
  )
  hist_cells <- whep:::.nb_regime_cells(list(
    .npp_cache = hist_npp,
    cell_polity = hist_cp
  ))
  testthat::expect_identical(seen_hist$polity_code, "F228-1945-1991")
  testthat::expect_equal(hist_cells$irrigated_ha, 40, tolerance = 1e-12)

  # Multi-year dynamic grid slices per year without leaking area_code.
  epoch_grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,     ~area_code, ~start_year, ~end_year, ~polity_frac,
    37.25, 55.75, "F228-1945-1991", 228L,       1945L,       1991L,     1,
    37.25, 55.75, "RUS-1991-2014",  185L,       1991L,       2014L,     1
  )
  seen_calls <- list()
  testthat::local_mocked_bindings(
    .sci_engine_crops = function(years, country_grid, inputs = NULL) {
      seen_calls[[as.character(years)]] <<- country_grid
      tibble::tibble(
        lon = country_grid$lon,
        lat = country_grid$lat,
        polity_code = country_grid$polity_code,
        item_prod_code = 15L,
        year = as.integer(years),
        rainfed_ha = 60,
        irrigated_ha = 40
      )
    },
    .package = "whep"
  )
  multi_areas <- whep:::.nb_regime_areas(
    list(country_grid = epoch_grid),
    years = c(1961L, 2010L, 2020L)
  )
  testthat::expect_identical(seen_calls[["1961"]]$polity_code, "F228-1945-1991")
  testthat::expect_identical(seen_calls[["2010"]]$polity_code, "RUS-1991-2014")
  testthat::expect_false("area_code" %in% names(seen_calls[["1961"]]))
  testthat::expect_false("2020" %in% names(seen_calls))
  testthat::expect_identical(sort(unique(multi_areas$year)), c(1961L, 2010L))

  empty_areas <- whep:::.nb_regime_areas(
    list(country_grid = epoch_grid),
    years = 2020L
  )
  testthat::expect_identical(nrow(empty_areas), 0L)
})

testthat::test_that("build_nitrogen_balance avoids get_primary_production rebuild when production is supplied (#1832)", {
  base_data <- .regime_residue_data()
  n_inputs <- .regime_residue_inputs(base_data)
  keys <- dplyr::distinct(
    n_inputs,
    .data$lon,
    .data$lat,
    .data$polity_code,
    .data$item_cbs_code,
    .data$year
  )
  drivers <- tidyr::crossing(keys, fert_type = c("Synthetic", "Recycling")) |>
    dplyr::mutate(moisture_regime = "wet")
  leach_drivers <- dplyr::mutate(keys, moisture_regime = "wet")
  methods <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    n2o_indirect = "ipcc2019",
    leaching = "ipcc_fracleach",
    regime = "yield_split"
  )

  full_prod <- tidyr::expand_grid(
    year = 1961:2023,
    item_prod_code = c(15L, 56L),
    tibble::tribble(
      ~polity_code,    ~factor,
      "ESP-1800-2025", 1,
      "FRA-1945-2025", 3,
      "PRT-1975-2025", 0.2
    )
  ) |>
    dplyr::mutate(
      tonnes = 1000 *
        dplyr::if_else(.data$item_prod_code == 15L, 4, 6) *
        .data$factor,
      ha = 1000
    ) |>
    tidyr::pivot_longer(
      c("tonnes", "ha"),
      names_to = "unit",
      values_to = "value"
    ) |>
    dplyr::mutate(extra_col = "drop_me")
  attr(full_prod, ".cb_extracts") <- list(blob = seq_len(50L))
  single_year_prod <- dplyr::filter(full_prod, .data$year == 2010L)

  make_data <- function(regime_production = NULL, primary_prod = NULL) {
    d <- base_data
    d$.npp_cache <- NULL
    d$n_inputs <- n_inputs
    d$n_balance_drivers <- drivers
    d$n_balance_leaching_drivers <- leach_drivers
    d$regime_production <- regime_production
    d$primary_prod <- primary_prod
    d
  }

  # 1. Explicit data$regime_production alongside single-year data$primary_prod
  #    (the driver's layout) must call get_primary_production() 0 times.
  calls <- 0L
  testthat::local_mocked_bindings(
    get_primary_production = function(years = NULL, example = FALSE) {
      calls <<- calls + 1L
      dplyr::filter(full_prod, .data$year %in% years)
    },
    .package = "whep"
  )
  out_reg <- whep::build_nitrogen_balance(
    methods = methods,
    resolution = "grid",
    data = make_data(
      regime_production = whep:::.ryr_trim_production(full_prod),
      primary_prod = single_year_prod
    )
  )
  testthat::expect_identical(calls, 0L)
  testthat::expect_setequal(
    unique(out_reg$water_regime),
    c("rainfed", "irrigated")
  )

  # 2. Full-window data$primary_prod (1961:2023) with regime_production = NULL
  #    is reused directly with 0 calls to get_primary_production().
  out_full_pp <- whep::build_nitrogen_balance(
    methods = methods,
    resolution = "grid",
    data = make_data(regime_production = NULL, primary_prod = full_prod)
  )
  testthat::expect_identical(calls, 0L)
  testthat::expect_equal(out_full_pp, out_reg, tolerance = 1e-12)

  # 3. Single-year data$primary_prod alone must NOT silently truncate yield
  #    bounds; it falls back to get_primary_production(years = 1961:2023).
  seen_years <- NULL
  testthat::local_mocked_bindings(
    get_primary_production = function(years = NULL, example = FALSE) {
      calls <<- calls + 1L
      seen_years <<- years
      dplyr::filter(full_prod, .data$year %in% years)
    },
    .package = "whep"
  )
  out_fallback <- whep::build_nitrogen_balance(
    methods = methods,
    resolution = "grid",
    data = make_data(regime_production = NULL, primary_prod = single_year_prod)
  )
  testthat::expect_identical(calls, 1L)
  testthat::expect_identical(seen_years, 1961:2023)
  testthat::expect_equal(out_fallback, out_reg, tolerance = 1e-12)
})

# -- Opt-in uncovered_ratio guard and divergence diagnostic (#1537) ----------

testthat::test_that("methods$uncovered_ratio defaults to area_split and aborts on uncovered dual-regime cells (#1537)", {
  testthat::expect_identical(
    whep:::.nb_methods(list())$uncovered_ratio,
    "area_split"
  )
  testthat::expect_identical(
    whep:::.nb_methods(list(uncovered_ratio = "abort"))$uncovered_ratio,
    "abort"
  )
  testthat::expect_error(
    whep:::.nb_methods(list(uncovered_ratio = "guess")),
    class = "rlang_error"
  )

  # Drop the ratio for the dual-regime cell at lon = 0.25 (item_prod 15 /
  # item_cbs 2511) while keeping lon = 0.75 (zero production -> area_no_production).
  data_gap <- .regime_share_data()
  data_gap$regime_ratio <- data_gap$regime_ratio[
    data_gap$regime_ratio$lon != 0.25,
  ]

  # Default "area_split" preserves area-share fallback and stamps "no_ratio"
  # (distinct from "area_no_production" at lon = 0.75).
  shares_default <- suppressMessages(
    whep:::.nb_regime_shares(data_gap, .regime_key)
  )
  shares_explicit <- suppressMessages(
    whep:::.nb_regime_shares(
      data_gap,
      .regime_key,
      uncovered_ratio = "area_split"
    )
  )
  testthat::expect_identical(shares_explicit, shares_default)
  uncov_row <- dplyr::filter(shares_default, .data$lon == 0.25)
  testthat::expect_equal(uncov_row$irrigated_area_share, 0.25)
  testthat::expect_equal(uncov_row$irrigated_yield_share, 0.25)
  testthat::expect_identical(uncov_row$method_regime_share, "no_ratio")
  no_prod_row <- dplyr::filter(shares_default, .data$lon == 0.75)
  testthat::expect_identical(
    no_prod_row$method_regime_share,
    "area_no_production"
  )

  # Default "area_split" on fully covered data is bit-for-bit identical.
  data_full <- .regime_share_data()
  testthat::expect_identical(
    whep:::.nb_regime_shares(data_full, .regime_key, uncovered_ratio = "abort"),
    whep:::.nb_regime_shares(data_full, .regime_key)
  )

  # Single-regime trivial cells absent from regime_ratio do not abort.
  data_trivial <- .regime_share_data()
  data_trivial$regime_areas$irrigated_ha[1] <- 0
  data_trivial$regime_ratio <- data_trivial$regime_ratio[
    data_trivial$regime_ratio$lon != 0.25,
  ]
  shares_trivial <- whep:::.nb_regime_shares(
    data_trivial,
    .regime_key,
    uncovered_ratio = "abort"
  )
  testthat::expect_equal(nrow(shares_trivial), 2L)

  # uncovered_ratio = "abort" aborts loudly naming polity, item_cbs, item_prod,
  # year, and cell coordinates.
  err <- testthat::expect_error(
    whep:::.nb_regime_items(data_gap, uncovered_ratio = "abort"),
    class = "whep_regime_ratio_uncovered"
  )
  testthat::expect_match(conditionMessage(err), "ESP-1800-2025")
  testthat::expect_match(conditionMessage(err), "2511")
  testthat::expect_match(conditionMessage(err), "15")
  testthat::expect_match(conditionMessage(err), "2010")
  testthat::expect_match(conditionMessage(err), "0\\.25")

  # Wired end-to-end through build_nitrogen_balance() and ignored under
  # regime = "area_split".
  n_inputs <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~fert_type,  ~n_input_t,
    0.25, 40.25, "ESP-1800-2025", 2511L,          2010L, "synthetic", 100
  )
  npp_bal <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~item_cbs_code, ~year,
    ~production_t, ~area_ha, ~product_n_t, ~residue_n_t, ~root_n_t,
    ~residue_soil_n_t, ~residue_dm_t, ~product_dm_t, ~root_dm_t,
    ~residue_soil_dm_t,
    0.25, 40.25, "ESP-1800-2025", 15L, 2511L, 2010L,
    100, 40, 2, 1, 0.5, 0.8, 50, 80, 20, 40
  )
  drivers <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~fert_type,  ~moisture_regime,
    0.25, 40.25, "ESP-1800-2025", 2511L,          2010L, "Synthetic", "wet"
  )
  leach_drivers <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~moisture_regime,
    0.25, 40.25, "ESP-1800-2025", 2511L,          2010L, "wet"
  )
  bal_data <- list(
    n_inputs = n_inputs,
    npp_n_input = npp_bal,
    regime_areas = data_gap$regime_areas[1, ],
    regime_ratio = data_gap$regime_ratio,
    regime_production = data_gap$regime_production,
    n_balance_drivers = drivers,
    n_balance_leaching_drivers = leach_drivers
  )
  base_m <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    n2o_indirect = "ipcc2019",
    leaching = "ipcc_fracleach",
    regime = "yield_split"
  )
  testthat::expect_error(
    whep::build_nitrogen_balance(
      methods = c(base_m, list(uncovered_ratio = "abort")),
      resolution = "grid",
      data = bal_data
    ),
    class = "whep_regime_ratio_uncovered"
  )
  bal_area_fallback <- suppressMessages(whep::build_nitrogen_balance(
    methods = base_m,
    resolution = "grid",
    data = bal_data
  ))
  testthat::expect_identical(
    unique(bal_area_fallback$method_regime_split),
    "no_ratio"
  )
  bal_regime_area <- whep::build_nitrogen_balance(
    methods = utils::modifyList(
      base_m,
      list(regime = "area_split", uncovered_ratio = "abort")
    ),
    resolution = "grid",
    data = bal_data
  )
  testthat::expect_identical(
    bal_regime_area,
    whep::build_nitrogen_balance(
      methods = utils::modifyList(base_m, list(regime = "area_split")),
      resolution = "grid",
      data = bal_data
    )
  )
})

testthat::test_that("diagnose_regime_ratio_divergence reports exact counts, quantiles, and coverage (#1537)", {
  # 1. Identical tables: zero divergence, 100% shared.
  tbl <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~ratio_unbounded,
    0.25, 40.25, "ESP-1800-2025", 15L,             2010L, 1.5,
    0.75, 40.25, "ESP-1800-2025", 15L,             2010L, 2.0
  )
  same <- whep::diagnose_regime_ratio_divergence(tbl, tbl)
  testthat::expect_identical(names(same), c("summary", "by_group", "cells"))
  testthat::expect_identical(same$summary$item_key, "item_prod_code")
  testthat::expect_identical(same$summary$ratio_col_carbon, "ratio_unbounded")
  testthat::expect_identical(same$summary$ratio_col_nitrogen, "ratio_unbounded")
  testthat::expect_identical(same$summary$n_shared, 2L)
  testthat::expect_identical(same$summary$n_carbon_only, 0L)
  testthat::expect_identical(same$summary$n_nitrogen_only, 0L)
  testthat::expect_identical(same$summary$n_divergent, 0L)
  testthat::expect_equal(same$summary$share_shared, 1)
  testthat::expect_equal(same$summary$share_divergent, 0)
  testthat::expect_equal(same$summary$max_abs_diff, 0)
  testthat::expect_equal(same$summary$max_rel_diff, 0)

  # 2. Overlapping, divergent, coverage-mismatched, and NA-mismatched tables
  #    (also testing cross-column matching: regime_ratio vs ratio).
  c_tbl <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~regime_ratio,
    0.25, 40.25, "ESP-1800-2025", 15L,             2010L, 2.0,
    0.75, 40.25, "ESP-1800-2025", 15L,             2010L, 1.5,
    1.25, 40.25, "ESP-1800-2025", 15L,             2010L, 2.5,
    1.75, 40.25, "ESP-1800-2025", 27L,             2010L, NA_real_,
    2.25, 40.25, "ESP-1800-2025", 27L,             2010L, 1.8
  )
  n_tbl <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~ratio,
    0.25, 40.25, "ESP-1800-2025", 15L,             2010L, 1.5,
    0.75, 40.25, "ESP-1800-2025", 15L,             2010L, 1.5,
    1.25, 40.25, "ESP-1800-2025", 15L,             2010L, 2.0,
    1.75, 40.25, "ESP-1800-2025", 27L,             2010L, 1.6,
    2.75, 40.25, "ESP-1800-2025", 27L,             2010L, 1.4
  )
  div <- whep::diagnose_regime_ratio_divergence(c_tbl, n_tbl)
  s <- div$summary
  testthat::expect_identical(s$ratio_col_carbon, "regime_ratio")
  testthat::expect_identical(s$ratio_col_nitrogen, "ratio")
  testthat::expect_identical(s$n_carbon, 5L)
  testthat::expect_identical(s$n_nitrogen, 5L)
  testthat::expect_identical(s$n_union, 6L)
  testthat::expect_identical(s$n_shared, 4L)
  testthat::expect_identical(s$n_carbon_only, 1L)
  testthat::expect_identical(s$n_nitrogen_only, 1L)
  testthat::expect_identical(s$n_compared, 3L)
  testthat::expect_identical(s$n_na_mismatch, 1L)
  testthat::expect_identical(s$n_divergent, 3L)
  testthat::expect_equal(s$share_shared, 4 / 6)
  testthat::expect_equal(s$share_divergent, 3 / 4)

  # Finite diffs: |2.0-1.5|=0.5 (rel 0.25), |1.5-1.5|=0 (rel 0), |2.5-2.0|=0.5 (rel 0.2)
  expected_abs <- c(0, 0.5, 0.5)
  expected_rel <- c(0, 0.2, 0.25)
  testthat::expect_equal(s$median_abs_diff, stats::median(expected_abs))
  testthat::expect_equal(
    s$p95_abs_diff,
    unname(stats::quantile(expected_abs, 0.95))
  )
  testthat::expect_equal(s$max_abs_diff, 0.5)
  testthat::expect_equal(s$median_rel_diff, stats::median(expected_rel))
  testthat::expect_equal(
    s$p95_rel_diff,
    unname(stats::quantile(expected_rel, 0.95))
  )
  testthat::expect_equal(s$max_rel_diff, 0.25)
  testthat::expect_identical(nrow(div$by_group), 2L)
  testthat::expect_identical(nrow(div$cells), 6L)
  testthat::expect_setequal(
    unique(div$cells$coverage),
    c("shared", "carbon_only", "nitrogen_only")
  )

  # 3. CBS-grain tables keyed on item_cbs_code work cleanly.
  cbs_c <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~ratio,
    0.25, 40.25, "ESP-1800-2025", 2511L,          2010L, 1.6
  )
  cbs_n <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~ratio,
    0.25, 40.25, "ESP-1800-2025", 2511L,          2010L, 1.2
  )
  cbs_div <- whep::diagnose_regime_ratio_divergence(cbs_c, cbs_n)
  testthat::expect_identical(cbs_div$summary$item_key, "item_cbs_code")
  testthat::expect_equal(cbs_div$summary$max_abs_diff, 0.4)
  testthat::expect_equal(cbs_div$summary$max_rel_diff, 0.4 / 1.6)

  # 4. Empty fixtures return typed empty tables and NA quantiles without warning.
  empty_c <- tbl[0L, ]
  empty_n <- tbl[0L, ]
  testthat::expect_no_warning(
    emp <- whep::diagnose_regime_ratio_divergence(empty_c, empty_n)
  )
  testthat::expect_identical(emp$summary$n_union, 0L)
  testthat::expect_identical(emp$summary$n_shared, 0L)
  testthat::expect_true(is.na(emp$summary$max_abs_diff))
  testthat::expect_true(is.na(emp$summary$share_shared))
  testthat::expect_identical(nrow(emp$by_group), 0L)
  testthat::expect_identical(nrow(emp$cells), 0L)

  # 5. Invalid arguments abort loudly with whep_regime_ratio_divergence_input.
  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence("not_df", tbl),
    class = "whep_regime_ratio_divergence_input"
  )
  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence(
      dplyr::select(tbl, -"polity_code"),
      tbl
    ),
    class = "whep_regime_ratio_divergence_input"
  )
  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence(
      dplyr::select(tbl, -"item_prod_code"),
      tbl
    ),
    class = "whep_regime_ratio_divergence_input"
  )
  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence(
      dplyr::bind_rows(tbl, tbl[1L, ]),
      tbl
    ),
    class = "whep_regime_ratio_divergence_input"
  )
  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence(tbl, tbl, ratio_col = "missing_col"),
    class = "whep_regime_ratio_divergence_input"
  )
  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence(tbl, tbl, tol = -1),
    class = "whep_regime_ratio_divergence_input"
  )
})

testthat::test_that("diagnose_regime_ratio_divergence quantifies real country-normaliser divergence on separate pools (#1537)", {
  # Offline fixture exercising build_regime_yield_ratio() on two different cell
  # pools for the same polity-crop-year (carbon has 3 cells, nitrogen has 2),
  # reproducing #1537's exact normaliser shift and showing sharing eliminates it.
  lpjml_3 <- tibble::tribble(
    ~lon, ~lat,  ~year, ~lpjml_crop,         ~yield_rainfed, ~yield_irrigated,
    ~stand_frac_rainfed, ~stand_frac_irrigated, ~method_regime_yield,
    0.25, 40.25, 2010L, "temperate cereals", 2.0,            3.0, 0.5, 0.5, "lpjml",
    0.75, 40.25, 2010L, "temperate cereals", 2.0,            4.0, 0.5, 0.5, "lpjml",
    1.25, 40.25, 2010L, "temperate cereals", 2.0,            8.0, 0.5, 0.5, "lpjml"
  )
  ratio_data <- list(
    spam = tibble::tribble(
      ~iso3, ~spam_crop, ~technology, ~harvested_area_ha, ~production_t,
      "ESP", "whea",     "I",         100,                500,
      "ESP", "whea",     "R",         400,                1000
    ),
    fertilizer = tibble::tribble(
      ~`Area Code`, ~Year, ~Element,           ~Item,                         ~Value,
      203L,         2010L, "Agricultural Use", "Nutrient nitrogen N (total)", 1000
    ),
    cropland = tibble::tribble(
      ~polity_code,    ~year, ~cropland_ha,
      "ESP-1800-2025", 2010L, 1000
    ),
    lpjml = lpjml_3,
    lpjml_window = lpjml_3,
    lpjml_grid = dplyr::distinct(lpjml_3, .data$lon, .data$lat)
  )
  carbon_cells <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year,
    0.25, 40.25, "ESP-1800-2025", 15L,             2010L,
    0.75, 40.25, "ESP-1800-2025", 15L,             2010L,
    1.25, 40.25, "ESP-1800-2025", 15L,             2010L
  )
  nitrogen_cells <- carbon_cells[1:2, ]

  c_ratio <- whep::build_regime_yield_ratio(carbon_cells, data = ratio_data)
  n_ratio <- whep::build_regime_yield_ratio(nitrogen_cells, data = ratio_data)

  sep_diag <- whep::diagnose_regime_ratio_divergence(c_ratio, n_ratio)
  testthat::expect_identical(sep_diag$summary$n_shared, 2L)
  testthat::expect_identical(sep_diag$summary$n_carbon_only, 1L)
  testthat::expect_identical(sep_diag$summary$n_nitrogen_only, 0L)
  testthat::expect_identical(sep_diag$summary$n_divergent, 2L)
  testthat::expect_gt(sep_diag$summary$max_abs_diff, 0)
  testthat::expect_gt(sep_diag$summary$max_rel_diff, 0)

  # Sharing the carbon ratio onto nitrogen's cells eliminates divergence.
  shared_n <- dplyr::semi_join(
    c_ratio,
    nitrogen_cells,
    by = c("lon", "lat", "polity_code", "item_prod_code", "year")
  )
  sh_diag <- whep::diagnose_regime_ratio_divergence(c_ratio, shared_n)
  testthat::expect_identical(sh_diag$summary$n_shared, 2L)
  testthat::expect_identical(sh_diag$summary$n_divergent, 0L)
  testthat::expect_equal(sh_diag$summary$max_abs_diff, 0)
})

# -- Opt-in CBS residue anchor wiring (#1653) --------------------------------

.nb_anchor_fixture <- function(anchor = "ensemble") {
  prod_2010 <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~year, ~unit,    ~value,
    "BRA-1909-2025", 156L,            2536L,          NA_integer_,     2010L, "tonnes", 717462101,
    "BRA-1909-2025", 156L,            2536L,          NA_integer_,     2010L, "ha",     9076706,
    "MYS-1965-2025", 254L,            254L,           NA_integer_,     2010L, "tonnes", 83090935,
    "MYS-1965-2025", 254L,            254L,           NA_integer_,     2010L, "ha",     4850000,
    "ESP-1800-2025", 15L,             2511L,          NA_integer_,     2010L, "tonnes", 160,
    "ESP-1800-2025", 15L,             2511L,          NA_integer_,     2010L, "ha",     40
  )
  bound_prod <- tidyr::expand_grid(
    tibble::tribble(
      ~item_prod_code, ~yield_base,
      156L,            717462101 / 9076706,
      254L,            83090935 / 4850000,
      15L,             4.0
    ),
    tibble::tribble(
      ~polity_code,    ~factor,
      "ARG-1861-2025", 3.0,
      "CHL-1883-2025", 0.2
    ),
    year = 2001:2010
  ) |>
    dplyr::mutate(
      tonnes = 1000 * .data$yield_base * .data$factor,
      ha = 1000
    ) |>
    tidyr::pivot_longer(
      c("tonnes", "ha"),
      names_to = "unit",
      values_to = "value"
    ) |>
    dplyr::select("year", "polity_code", "item_prod_code", "unit", "value") |>
    dplyr::bind_rows(dplyr::select(
      prod_2010,
      "year",
      "polity_code",
      "item_prod_code",
      "unit",
      "value"
    ))
  coords <- tibble::tribble(
    ~lon,   ~lat,   ~polity_code,    ~item_prod_code, ~item_cbs_code, ~irr_share, ~ratio_unbounded,
    -47.25, -21.25, "BRA-1909-2025", "156",           2536L,          0.4,        1.5,
    102.25,   3.25, "MYS-1965-2025", "254",           254L,           0.3,        1.4,
     -3.75,  40.25, "ESP-1800-2025", "15",            2511L,          0.25,       1.8
  )
  wide <- whep:::.sci_crop_prod_wide(prod_2010) |>
    dplyr::inner_join(
      coords[, c(
        "lon",
        "lat",
        "polity_code",
        "item_prod_code",
        "item_cbs_code"
      )],
      by = c("polity_code", "item_prod_code")
    )
  npp_raw <- whep:::.sci_crop_npp(wide, residue_anchor = anchor)
  npp_cn <- npp_raw |>
    whep::calculate_residue_destinies(
      method = "recovery_regional",
      bedding = "fraction",
      bedding_fraction = 0.2
    ) |>
    whep::calculate_npp_carbon_nitrogen()
  n_inputs <- dplyr::bind_rows(
    dplyr::transmute(
      npp_cn,
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      year = .data$year,
      fert_type = "recycling",
      n_input_t = .data$residue_soil_n_t + .data$root_n_t
    ),
    dplyr::transmute(
      npp_cn,
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      year = .data$year,
      fert_type = "synthetic",
      n_input_t = 100
    )
  )
  reg_areas <- wide |>
    dplyr::inner_join(
      coords[, c("polity_code", "item_prod_code", "irr_share")],
      by = c("polity_code", "item_prod_code")
    ) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      item_prod_code = as.integer(.data$item_prod_code),
      year = .data$year,
      rainfed_ha = .data$area_ha * (1 - .data$irr_share),
      irrigated_ha = .data$area_ha * .data$irr_share
    )
  reg_ratio <- coords |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      item_prod_code = as.integer(.data$item_prod_code),
      year = 2010L,
      ratio_unbounded = .data$ratio_unbounded
    )
  drv <- tidyr::expand_grid(
    dplyr::distinct(
      n_inputs,
      .data$lon,
      .data$lat,
      .data$polity_code,
      .data$item_cbs_code,
      .data$year
    ),
    fert_type = c("Synthetic", "Recycling")
  ) |>
    dplyr::mutate(moisture_regime = "wet")
  ldrv <- dplyr::distinct(
    n_inputs,
    .data$lon,
    .data$lat,
    .data$polity_code,
    .data$item_cbs_code,
    .data$year
  ) |>
    dplyr::mutate(moisture_regime = "wet")
  list(
    npp_cn = npp_cn,
    data = list(
      n_inputs = n_inputs,
      npp_n_input = npp_raw,
      residue_destiny_input = npp_raw,
      residue_bedding = "fraction",
      residue_bedding_fraction = 0.2,
      regime_areas = reg_areas,
      regime_ratio = reg_ratio,
      regime_production = bound_prod,
      n_balance_drivers = drv,
      n_balance_leaching_drivers = ldrv
    )
  )
}

testthat::test_that("build_nitrogen_balance threads methods$residue_anchor and conserves CBS cane/palm DM (#1653)", {
  testthat::expect_identical(
    whep:::.nb_methods(list())$residue_anchor,
    "ensemble"
  )
  testthat::expect_identical(
    whep:::.nb_methods(list(residue_anchor = "cbs_anchored"))$residue_anchor,
    "cbs_anchored"
  )
  testthat::expect_error(
    whep:::.nb_methods(list(residue_anchor = "guess")),
    class = "rlang_error"
  )

  fx_ens <- .nb_anchor_fixture("ensemble")
  fx_anc <- .nb_anchor_fixture("cbs_anchored")
  base_m <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    n2o_indirect = "ipcc2019",
    leaching = "ipcc_fracleach",
    regime = "yield_split"
  )

  # Default (omitted) and explicit residue_anchor = "ensemble" are bit-for-bit
  # identical and stamp method_residue_anchor = "ensemble".
  bal_def <- suppressMessages(whep::build_nitrogen_balance(
    methods = base_m,
    resolution = "grid",
    data = fx_ens$data
  ))
  bal_ens <- suppressMessages(whep::build_nitrogen_balance(
    methods = c(base_m, list(residue_anchor = "ensemble")),
    resolution = "grid",
    data = fx_ens$data
  ))
  bal_anc <- suppressMessages(whep::build_nitrogen_balance(
    methods = c(base_m, list(residue_anchor = "cbs_anchored")),
    resolution = "grid",
    data = fx_anc$data
  ))
  testthat::expect_identical(bal_def, bal_ens)
  testthat::expect_true(all(bal_ens$method_residue_anchor == "ensemble"))
  testthat::expect_true(all(bal_anc$method_residue_anchor == "cbs_anchored"))

  # Unsplit balance (regime = "none") keeps legacy column set without
  # method_residue_anchor.
  bal_none <- suppressMessages(whep::build_nitrogen_balance(
    methods = utils::modifyList(base_m, list(regime = "none")),
    resolution = "grid",
    data = fx_ens$data
  ))
  testthat::expect_false("method_residue_anchor" %in% names(bal_none))

  # Sugar cane (2536) and oil palm (254) residue removals drop ~1.16x and ~2.18x
  # under cbs_anchored while wheat (2511) is bit-for-bit identical.
  rem_sum <- function(df, code) {
    sub <- df[df$item_cbs_code == code, ]
    sum(
      sub$used_residue_n_t +
        sub$bedding_residue_n_t +
        sub$burnt_residue_n_t
    )
  }
  testthat::expect_equal(
    rem_sum(bal_ens, 2536L) / rem_sum(bal_anc, 2536L),
    1.162265,
    tolerance = 1e-4
  )
  testthat::expect_equal(
    rem_sum(bal_ens, 254L) / rem_sum(bal_anc, 254L),
    2.177675,
    tolerance = 1e-4
  )
  wheat_ens <- bal_ens[bal_ens$item_cbs_code == 2511L, ]
  wheat_anc <- bal_anc[bal_anc$item_cbs_code == 2511L, ]
  testthat::expect_identical(
    dplyr::select(wheat_anc, -"method_residue_anchor"),
    dplyr::select(wheat_ens, -"method_residue_anchor")
  )

  # Gridded rainfed + irrigated residue N conserves exact CBS Hassuani (0.14)
  # and Malaysia NBS (60/83.09) totals (< 1e-9), and per-regime shares equal
  # exact production shares (0.50/0.50 for cane; 0.375/0.625 for oil palm).
  for (code in c(2536L, 254L)) {
    sub <- bal_anc[bal_anc$item_cbs_code == code, ]
    ref <- fx_anc$npp_cn[fx_anc$npp_cn$item_cbs_code == code, ]
    res_n_frac <- ref$residue_n_t / ref$residue_dm_t
    ref_rem_n <- (ref$residue_feed_dm_t +
      ref$residue_bedding_dm_t +
      ref$residue_burn_dm_t) *
      res_n_frac
    grid_rem_n <- sum(
      sub$used_residue_n_t +
        sub$bedding_residue_n_t +
        sub$burnt_residue_n_t
    )
    testthat::expect_equal(grid_rem_n, ref_rem_n, tolerance = 1e-9)
    recovered_dm <- (grid_rem_n + ref$residue_soil_n_t) / res_n_frac
    expected_dm <- if (code == 2536L) 0.14 * 717462101 else 60e6
    testthat::expect_equal(recovered_dm, expected_dm, tolerance = 1e-9)
  }
  cane_ir <- bal_anc$used_residue_n_t[
    bal_anc$item_cbs_code == 2536L & bal_anc$water_regime == "irrigated"
  ]
  cane_tot <- sum(bal_anc$used_residue_n_t[bal_anc$item_cbs_code == 2536L])
  testthat::expect_equal(cane_ir / cane_tot, 0.5, tolerance = 1e-12)

  palm_ir <- bal_anc$used_residue_n_t[
    bal_anc$item_cbs_code == 254L & bal_anc$water_regime == "irrigated"
  ]
  palm_tot <- sum(bal_anc$used_residue_n_t[bal_anc$item_cbs_code == 254L])
  testthat::expect_equal(palm_ir / palm_tot, 0.375, tolerance = 1e-12)

  # Bedding attachment path (.nb_attach_regime_layer) threads residue_anchor
  # and gives bedding_factor == 1 exactly on anchored cane and oil palm.
  d_bed <- fx_anc$data
  d_bed$n_inputs <- NULL
  attached <- whep:::.nb_attach_regime_layer(
    d_bed,
    whep:::.nb_key("grid"),
    "grid",
    "yield_split",
    residue_anchor = "cbs_anchored"
  )
  bf <- attached$.regime_bedding_factors
  testthat::expect_equal(
    bf$bedding_factor[bf$item_prod_code %in% c(156L, 254L)],
    c(1, 1),
    tolerance = 1e-12
  )

  # Invalid residue_anchor aborts at every regime-layer boundary.
  testthat::expect_error(
    whep:::.nb_regime_layer(
      fx_anc$data,
      whep:::.nb_key("grid"),
      "yield_split",
      residue_anchor = "guess"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.nb_attach_regime_layer(
      d_bed,
      whep:::.nb_key("grid"),
      "grid",
      "yield_split",
      residue_anchor = "guess"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.nb_split_balance(
      fx_anc$data$n_inputs,
      fx_anc$data,
      whep:::.nb_key("grid"),
      "grid",
      "yield_split",
      residue_anchor = "guess"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.nb_item_part_factors(
      tibble::tibble(),
      whep:::.nb_residue_item_key(),
      residue_anchor = "guess"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.nb_evaluate_parts(tibble::tibble(), residue_anchor = "guess"),
    class = "rlang_error"
  )
})

# ---- Offline mathematical invariants and edge cases -------------------------

testthat::test_that("diagnose_regime_ratio_divergence satisfies conservation, swap symmetry, and boundary rules", {
  c_tbl <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~ratio,
    0.251, 40.25, "ESP-1800-2025", 15L,             2010L, 2.0,
    0.75,  40.25, "ESP-1800-2025", 15L,             2010L, 0.0,
    1.25,  40.25, "ESP-1800-2025", 15L,             2010L, 0.0,
    1.75,  40.25, "ESP-1800-2025", 27L,             2010L, NA_real_,
    2.25,  40.25, "ESP-1800-2025", 27L,             2010L, 1.5,
    2.75,  40.25, "ESP-1800-2025", 27L,             2010L, NA_real_,
    3.25,  40.25, "FRA-1945-2025", 15L,             2010L, 1.8
  )
  n_tbl <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~ratio,
    0.249, 40.25, "ESP-1800-2025", 15L,             2010L, 1.5,
    0.75,  40.25, "ESP-1800-2025", 15L,             2010L, 0.0,
    1.25,  40.25, "ESP-1800-2025", 15L,             2010L, 1.2,
    1.75,  40.25, "ESP-1800-2025", 27L,             2010L, 1.4,
    2.25,  40.25, "ESP-1800-2025", 27L,             2010L, NA_real_,
    2.75,  40.25, "ESP-1800-2025", 27L,             2010L, NA_real_,
    3.75,  40.25, "FRA-1945-2025", 15L,             2010L, 1.9
  )

  d_cn <- whep::diagnose_regime_ratio_divergence(c_tbl, n_tbl, tol = 1e-12)
  d_cn2 <- whep::diagnose_regime_ratio_divergence(c_tbl, n_tbl, tol = 1e-12)
  testthat::expect_identical(d_cn2, d_cn)

  # Count conservation in summary and across by_group.
  s <- d_cn$summary
  g <- d_cn$by_group
  testthat::expect_identical(s$n_carbon, s$n_shared + s$n_carbon_only)
  testthat::expect_identical(s$n_nitrogen, s$n_shared + s$n_nitrogen_only)
  testthat::expect_identical(
    s$n_union,
    s$n_shared + s$n_carbon_only + s$n_nitrogen_only
  )
  testthat::expect_true(s$n_compared + s$n_na_mismatch <= s$n_shared)
  testthat::expect_true(s$n_divergent <= s$n_shared)
  testthat::expect_identical(sum(g$n_union), s$n_union)
  testthat::expect_identical(sum(g$n_shared), s$n_shared)
  testthat::expect_identical(sum(g$n_carbon_only), s$n_carbon_only)
  testthat::expect_identical(sum(g$n_nitrogen_only), s$n_nitrogen_only)
  testthat::expect_identical(sum(g$n_divergent), s$n_divergent)

  # Boundary cell checks:
  # - 0.251 & 0.249 round to 0.25 and match as shared (diff = 0.5)
  # - (0, 0) -> rel_diff = 0, not divergent
  # - (0, 1.2) -> abs_diff = 1.2, rel_diff = NA, divergent
  # - (NA, 1.4) & (1.5, NA) -> na_mismatch = 2, divergent
  # - (NA, NA) -> not na_mismatch, not divergent
  cells <- d_cn$cells
  c_round <- dplyr::filter(cells, .data$lon == 0.25)
  testthat::expect_identical(c_round$coverage, "shared")
  testthat::expect_equal(c_round$signed_diff, 0.5)
  c_zero0 <- dplyr::filter(cells, .data$lon == 0.75)
  testthat::expect_equal(c_zero0$rel_diff, 0)
  testthat::expect_false(c_zero0$divergent)
  c_zero_nz <- dplyr::filter(cells, .data$lon == 1.25)
  testthat::expect_equal(c_zero_nz$abs_diff, 1.2)
  testthat::expect_true(is.na(c_zero_nz$rel_diff))
  testthat::expect_true(c_zero_nz$divergent)
  c_nana <- dplyr::filter(cells, .data$lon == 2.75)
  testthat::expect_false(c_nana$divergent)
  testthat::expect_identical(s$n_na_mismatch, 2L)

  # Swap symmetry / antisymmetry.
  d_nc <- whep::diagnose_regime_ratio_divergence(n_tbl, c_tbl, tol = 1e-12)
  testthat::expect_identical(d_nc$summary$n_carbon, s$n_nitrogen)
  testthat::expect_identical(d_nc$summary$n_nitrogen, s$n_carbon)
  testthat::expect_identical(d_nc$summary$n_carbon_only, s$n_nitrogen_only)
  testthat::expect_identical(d_nc$summary$n_nitrogen_only, s$n_carbon_only)
  testthat::expect_identical(d_nc$summary$n_union, s$n_union)
  testthat::expect_identical(d_nc$summary$n_shared, s$n_shared)
  testthat::expect_identical(d_nc$summary$n_compared, s$n_compared)
  testthat::expect_identical(d_nc$summary$n_na_mismatch, s$n_na_mismatch)
  testthat::expect_identical(d_nc$summary$n_divergent, s$n_divergent)
  testthat::expect_equal(d_nc$summary$median_abs_diff, s$median_abs_diff)
  testthat::expect_equal(d_nc$summary$p95_abs_diff, s$p95_abs_diff)
  testthat::expect_equal(d_nc$summary$max_abs_diff, s$max_abs_diff)
  testthat::expect_equal(
    d_nc$cells$signed_diff,
    -d_cn$cells$signed_diff,
    tolerance = 1e-12
  )

  # Exact tolerance boundary: abs_diff == tol is NOT divergent, > tol IS.
  t_a <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    year = 2010L,
    ratio = 1.5
  )
  t_b <- dplyr::mutate(t_a, ratio = 1.75)
  testthat::expect_identical(
    whep::diagnose_regime_ratio_divergence(
      t_a,
      t_b,
      tol = 0.25
    )$summary$n_divergent,
    0L
  )
  testthat::expect_identical(
    whep::diagnose_regime_ratio_divergence(
      t_a,
      t_b,
      tol = 0.125
    )$summary$n_divergent,
    1L
  )
  testthat::expect_identical(
    whep::diagnose_regime_ratio_divergence(
      t_a,
      t_a,
      tol = 0
    )$summary$n_divergent,
    0L
  )

  # One-sided empty inputs produce 0 shared, share_shared = 0, NA quantiles.
  one_empty_c <- whep::diagnose_regime_ratio_divergence(t_a[0L, ], t_b)
  testthat::expect_identical(one_empty_c$summary$n_shared, 0L)
  testthat::expect_identical(one_empty_c$summary$n_nitrogen_only, 1L)
  testthat::expect_equal(one_empty_c$summary$share_shared, 0)
  testthat::expect_true(is.na(one_empty_c$summary$share_divergent))
  testthat::expect_true(is.na(one_empty_c$summary$max_abs_diff))
  one_empty_n <- whep::diagnose_regime_ratio_divergence(t_a, t_b[0L, ])
  testthat::expect_identical(one_empty_n$summary$n_carbon_only, 1L)
  testthat::expect_equal(one_empty_n$summary$share_shared, 0)

  # Auto-detection prefers shared ratio > ratio_unbounded > regime_ratio,
  # while explicit ratio_col overrides.
  multi_c <- dplyr::mutate(t_a, ratio_unbounded = 2.0, custom_r = 3.0)
  multi_n <- dplyr::mutate(t_b, ratio_unbounded = 2.5, custom_r = 3.0)
  d_auto <- whep::diagnose_regime_ratio_divergence(multi_c, multi_n)
  testthat::expect_identical(d_auto$summary$ratio_col_carbon, "ratio")
  testthat::expect_identical(d_auto$summary$ratio_col_nitrogen, "ratio")
  d_exp <- whep::diagnose_regime_ratio_divergence(
    multi_c,
    multi_n,
    ratio_col = "custom_r"
  )
  testthat::expect_identical(d_exp$summary$n_divergent, 0L)
})

testthat::test_that("diagnose_regime_ratio_divergence enforces error contracts and data.table immutability", {
  base_tbl <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    year = 2010L,
    ratio = 1.5
  )

  # Duplicate keys created after 2-decimal coordinate rounding abort cleanly.
  dup_round <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~ratio,
    0.251, 40.25, "ESP-1800-2025", 15L,             2010L, 1.5,
    0.254, 40.25, "ESP-1800-2025", 15L,             2010L, 1.6
  )
  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence(dup_round, base_tbl),
    class = "whep_regime_ratio_divergence_input"
  )

  # Invalid nitrogen_ratio, tol, ratio_col, and non-numeric ratio columns.
  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence(base_tbl, list()),
    class = "whep_regime_ratio_divergence_input"
  )
  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence(
      base_tbl,
      dplyr::select(base_tbl, -"year")
    ),
    class = "whep_regime_ratio_divergence_input"
  )
  for (bad_tol in list(NA_real_, Inf, "0", c(0, 1))) {
    testthat::expect_error(
      whep::diagnose_regime_ratio_divergence(base_tbl, base_tbl, tol = bad_tol),
      class = "whep_regime_ratio_divergence_input"
    )
  }
  for (bad_col in list("", NA_character_, c("ratio", "ratio"), 1L)) {
    testthat::expect_error(
      whep::diagnose_regime_ratio_divergence(
        base_tbl,
        base_tbl,
        ratio_col = bad_col
      ),
      class = "whep_regime_ratio_divergence_input"
    )
  }
  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence(
      dplyr::mutate(base_tbl, ratio = "1.5"),
      base_tbl
    ),
    class = "whep_regime_ratio_divergence_input"
  )
  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence(
      base_tbl,
      dplyr::mutate(base_tbl, ratio = "1.5")
    ),
    class = "whep_regime_ratio_divergence_input"
  )
  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence(
      dplyr::rename(base_tbl, unknown_r = "ratio"),
      base_tbl
    ),
    class = "whep_regime_ratio_divergence_input"
  )
  testthat::expect_error(
    whep::diagnose_regime_ratio_divergence(
      base_tbl,
      dplyr::rename(base_tbl, unknown_r = "ratio")
    ),
    class = "whep_regime_ratio_divergence_input"
  )

  # data.table inputs: pure tbl_df outputs, no .internal.selfref, no mutation.
  dt_c <- data.table::as.data.table(base_tbl)
  dt_n <- data.table::as.data.table(dplyr::mutate(base_tbl, ratio = 1.8))
  snap_c <- data.table::copy(dt_c)
  snap_n <- data.table::copy(dt_n)
  res <- whep::diagnose_regime_ratio_divergence(dt_c, dt_n)
  for (slot in c("summary", "by_group", "cells")) {
    testthat::expect_s3_class(res[[slot]], "tbl_df")
    testthat::expect_false(inherits(res[[slot]], "data.table"))
    testthat::expect_null(attr(res[[slot]], ".internal.selfref", exact = TRUE))
  }
  testthat::expect_identical(dt_c, snap_c)
  testthat::expect_identical(dt_n, snap_n)
})

testthat::test_that(".nb_split_regime conserves all 14 flow columns across extreme shares, negatives, and scaling", {
  area_cols <- whep:::.nb_regime_area_cols()
  yield_cols <- whep:::.nb_regime_yield_cols()
  res_cols <- whep:::.nb_regime_residue_cols()
  all_cols <- c(area_cols, yield_cols, res_cols)

  # Four keys covering share = 0, share = 1, interior split, and partial-NA share.
  x <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year,
    0.25, 40.25, "ESP-1800-2025", 2511L,          2010L,
    0.75, 40.25, "ESP-1800-2025", 2511L,          2010L,
    1.25, 40.25, "ESP-1800-2025", 2511L,          2010L,
    1.75, 40.25, "ESP-1800-2025", 2511L,          2010L
  )
  for (i in seq_along(all_cols)) {
    col <- all_cols[[i]]
    x[[col]] <- c(10, 20, 30, 40) * i
  }
  # Negative soil organic matter sequestration must still conserve across regimes.
  x$som_sequestration_n_t <- c(-5, -12, -8, -3)

  shares <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year,
    ~irrigated_area_share, ~irrigated_yield_share,
    0.25, 40.25, "ESP-1800-2025", 2511L,          2010L, 0.0, 0.0,
    0.75, 40.25, "ESP-1800-2025", 2511L,          2010L, 1.0, 1.0,
    1.25, 40.25, "ESP-1800-2025", 2511L,          2010L, 0.25, 0.60,
    1.75, 40.25, "ESP-1800-2025", 2511L,          2010L, 0.40, NA_real_
  )
  res_spec <- list(
    cols = rlang::set_names(res_cols),
    weights = NULL,
    stamp = "yield_share"
  )
  out <- whep:::.nb_split_regime(
    x,
    shares,
    .regime_key,
    area_cols = area_cols,
    yield_cols = yield_cols,
    residue = res_spec
  )
  testthat::expect_identical(
    whep:::.nb_split_regime(
      x,
      shares,
      .regime_key,
      area_cols = area_cols,
      yield_cols = yield_cols,
      residue = res_spec
    ),
    out
  )

  # Rainfed + irrigated sums back to unsplit for every single flow column.
  back <- out |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(all_cols), sum),
      .by = dplyr::all_of(.regime_key)
    ) |>
    dplyr::arrange(.data$lon)
  for (col in all_cols) {
    testthat::expect_equal(back[[col]], x[[col]], tolerance = 1e-12)
  }

  # Non-negativity on all non-negative input columns.
  nonneg_cols <- setdiff(all_cols, "som_sequestration_n_t")
  for (col in nonneg_cols) {
    testthat::expect_true(all(out[[col]] >= 0))
  }

  # Extreme share = 0 -> irrigated == 0; extreme share = 1 -> rainfed == 0.
  irr0 <- dplyr::filter(
    out,
    .data$lon == 0.25,
    .data$water_regime == "irrigated"
  )
  rf1 <- dplyr::filter(
    out,
    .data$lon == 0.75,
    .data$water_regime == "rainfed"
  )
  for (col in all_cols) {
    testthat::expect_equal(irr0[[col]], 0)
    testthat::expect_equal(rf1[[col]], 0)
  }

  # Partial-NA share at lon = 1.75 falls back to wholly rainfed + no_regime_share.
  part_na <- dplyr::filter(out, .data$lon == 1.75)
  testthat::expect_identical(
    unique(part_na$method_regime_split),
    "no_regime_share"
  )
  testthat::expect_equal(
    part_na$bnf[part_na$water_regime == "irrigated"],
    0
  )
  testthat::expect_equal(
    part_na$bnf[part_na$water_regime == "rainfed"],
    x$bnf[x$lon == 1.75]
  )

  # Linear scaling homogeneity & row-order invariance.
  k_sc <- 2.5
  x_scaled <- dplyr::mutate(
    x,
    dplyr::across(dplyr::all_of(all_cols), \(v) v * k_sc)
  )
  out_sc <- whep:::.nb_split_regime(
    x_scaled,
    shares,
    .regime_key,
    area_cols = area_cols,
    yield_cols = yield_cols,
    residue = res_spec
  )
  for (col in all_cols) {
    testthat::expect_equal(out_sc[[col]], out[[col]] * k_sc, tolerance = 1e-12)
  }
  out_rev <- whep:::.nb_split_regime(
    dplyr::slice(x, rev(seq_len(nrow(x)))),
    dplyr::slice(shares, rev(seq_len(nrow(shares)))),
    .regime_key,
    area_cols = area_cols,
    yield_cols = yield_cols,
    residue = res_spec
  )
  testthat::expect_equal(
    dplyr::arrange(out_rev, .data$lon, .data$water_regime),
    dplyr::arrange(out, .data$lon, .data$water_regime),
    tolerance = 1e-12
  )

  # Restricted provenance on x propagates through .nb_split_regime().
  x_res <- whep::whep_carry_access(
    dplyr::mutate(x, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  out_res <- whep:::.nb_split_regime(
    x_res,
    shares,
    .regime_key,
    area_cols = area_cols,
    yield_cols = yield_cols,
    residue = res_spec
  )
  testthat::expect_identical(whep::whep_data_access(out_res), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(out_res),
    class = "whep_restricted_publish"
  )
})

testthat::test_that("regime split helpers handle 0-row inputs, polity/none no-ops, error guards, and mocked areas", {
  # 0-row inputs across .nb_split_regime, .nb_split_tables, .nb_item_part_factors,
  # and .nb_bedding_factors preserve typed schemas cleanly.
  w0 <- .regime_wide()[0L, ]
  l0 <- .regime_long()[0L, ]
  s0 <- .regime_shares()[0L, ]
  st0 <- whep:::.nb_split_tables(w0, l0, s0, .regime_key, "yield_split")
  testthat::expect_identical(nrow(st0$x), 0L)
  testthat::expect_identical(nrow(st0$n_inputs), 0L)
  testthat::expect_true("water_regime" %in% names(st0$x))
  testthat::expect_true("water_regime" %in% names(st0$n_inputs))
  testthat::expect_identical(st0$key, c(.regime_key, "water_regime"))

  items0 <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    item_prod_code = integer(),
    item_cbs_code = integer(),
    year = integer(),
    rainfed_ha = numeric(),
    irrigated_ha = numeric(),
    production_t = numeric(),
    covered_row = logical(),
    method_regime_split = character(),
    ratio = numeric()
  )
  parts0 <- whep:::.nb_item_part_factors(items0, whep:::.nb_residue_item_key())
  testthat::expect_identical(nrow(parts0), 0L)
  bf0 <- whep:::.nb_bedding_factors(parts0)
  testthat::expect_identical(nrow(bf0), 0L)
  testthat::expect_true("bedding_factor" %in% names(bf0))

  # .nb_bedding_factors equals 1 identically when residue_factor == 1 and
  # rainfed + irrigated area fractions sum to 1.
  parts_unit <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~year, ~item_cbs_code,
    ~water_regime, ~area_frac, ~residue_factor,
    0.25, 40.25, "ESP-1800-2025", 15L,             2010L, 2511L,
    "rainfed",     0.7,        1.0,
    0.25, 40.25, "ESP-1800-2025", 15L,             2010L, 2511L,
    "irrigated",   0.3,        1.0
  )
  bf_unit <- whep:::.nb_bedding_factors(parts_unit)
  testthat::expect_equal(bf_unit$bedding_factor, 1.0, tolerance = 1e-12)

  # .nb_split_balance() no-op at resolution = "polity" or method = "none",
  # and aborts with whep_regime_shares_missing when shares/NPP are absent.
  ni_one <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    fert_type = "synthetic",
    n_input_t = 50
  )
  sb_none <- whep:::.nb_split_balance(
    ni_one,
    list(),
    .regime_key,
    "grid",
    "none"
  )
  testthat::expect_false("water_regime" %in% names(sb_none$x))
  testthat::expect_identical(sb_none$key, .regime_key)
  testthat::expect_identical(sb_none$n_inputs, ni_one)

  pol_key <- c("polity_code", "item_cbs_code", "year")
  ni_pol <- dplyr::select(ni_one, -"lon", -"lat")
  sb_pol <- whep:::.nb_split_balance(
    ni_pol,
    list(),
    pol_key,
    "polity",
    "yield_split"
  )
  testthat::expect_false("water_regime" %in% names(sb_pol$x))
  testthat::expect_identical(sb_pol$key, pol_key)

  testthat::expect_error(
    whep:::.nb_split_balance(
      ni_one,
      list(),
      .regime_key,
      "grid",
      "yield_split"
    ),
    class = "whep_regime_shares_missing"
  )

  # Out-of-range shares (-0.01, 1.01, Inf, -Inf), duplicate shares, missing cols.
  for (bad_sh in c(-0.01, 1.01, Inf, -Inf)) {
    sh_bad <- dplyr::mutate(.regime_shares(), irrigated_area_share = bad_sh)
    testthat::expect_error(
      whep:::.nb_split_regime(
        .regime_rows(),
        sh_bad,
        .regime_key,
        area_cols = "bnf",
        yield_cols = "synthetic"
      ),
      class = "whep_regime_share_range"
    )
  }
  dup_sh <- dplyr::bind_rows(.regime_shares(), .regime_shares()[1L, ])
  testthat::expect_error(
    whep:::.nb_split_regime(
      .regime_rows(),
      dup_sh,
      .regime_key,
      area_cols = "bnf",
      yield_cols = "synthetic"
    )
  )
  testthat::expect_error(
    whep:::.nb_split_regime(
      dplyr::select(.regime_rows(), -"bnf"),
      .regime_shares(),
      .regime_key,
      area_cols = "bnf",
      yield_cols = "synthetic"
    ),
    "bnf"
  )
  testthat::expect_error(
    whep:::.nb_regime_items(list(), uncovered_ratio = "invalid"),
    class = "rlang_error"
  )

  # Mocked .sci_read_country_grid and .sci_engine_crops forward engine_inputs.
  rec <- new.env(parent = emptyenv())
  rec$geo <- NULL
  rec$inputs <- NULL
  fake_grid <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    polity_frac = 1
  )
  fake_areas <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    year = 2010L,
    rainfed_ha = 30,
    irrigated_ha = 10
  )
  testthat::local_mocked_bindings(
    .sci_read_country_grid = function(geographic_key = "polity", ...) {
      rec$geo <- geographic_key
      fake_grid
    },
    .sci_engine_crops = function(years, country_grid, engine_inputs = NULL) {
      rec$inputs <- engine_inputs
      fake_areas
    },
    .package = "whep"
  )
  sentinel <- list(tag = "mock_engine")
  got_areas <- whep:::.nb_regime_areas(
    list(engine_inputs = sentinel),
    years = 2010L
  )
  testthat::expect_identical(rec$geo, "polity")
  testthat::expect_identical(rec$inputs, sentinel)
  testthat::expect_identical(got_areas, fake_areas)
})

testthat::test_that(".nb_regime_items skips production and ratio fetches when all covered production_t are NA (NBR-1)", {
  d <- list(
    .npp_cache = tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      item_prod_code = 15L,
      item_cbs_code = 2511L,
      year = 2010L,
      production_t = NA_real_,
      area_ha = 40
    ),
    regime_areas = tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      item_prod_code = 15L,
      year = 2010L,
      rainfed_ha = 30,
      irrigated_ha = 10
    )
  )
  testthat::local_mocked_bindings(
    get_primary_production = function(...) {
      cli::cli_abort("get_primary_production must not be called on 0 rows")
    },
    build_regime_yield_ratio = function(...) {
      cli::cli_abort("build_regime_yield_ratio must not be called on 0 rows")
    },
    .package = "whep"
  )
  items <- whep:::.nb_regime_items(d)
  testthat::expect_identical(nrow(items), 1L)
  testthat::expect_true(is.na(items$production_t))
  testthat::expect_true(items$covered_row)
  shares <- whep:::.nb_regime_shares_by_key(items, .regime_key)
  testthat::expect_identical(shares$method_regime_share, "area_no_production")
  testthat::expect_equal(shares$irrigated_area_share, 0.25)
  testthat::expect_equal(shares$irrigated_yield_share, 0.25)
  parts <- whep:::.nb_item_part_factors(items, whep:::.nb_residue_item_key())
  testthat::expect_identical(nrow(parts), 2L)
  testthat::expect_true(all(parts$method_residue_regime == "crop_density"))
})

testthat::test_that(".nb_split_tables and .nb_split_regime handle data.table inputs without crash or selfref leak (NBR-2)", {
  w_dt <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    synthetic = 100,
    recycling = 40,
    bnf = 10,
    prod_n_t = 80,
    area_ha = 50
  ) |>
    whep:::.nb_ensure_fert_cols() |>
    whep:::.nb_input_totals() |>
    data.table::as.data.table()
  l_dt <- data.table::data.table(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    fert_type = c("synthetic", "recycling", "bnf"),
    n_input_t = c(100, 40, 10)
  )
  s_dt <- data.table::data.table(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    irrigated_area_share = 0.3,
    irrigated_yield_share = 0.6
  )

  w_snap <- data.table::copy(w_dt)
  l_snap <- data.table::copy(l_dt)
  s_snap <- data.table::copy(s_dt)

  st <- whep:::.nb_split_tables(w_dt, l_dt, s_dt, .regime_key, "yield_split")
  for (slot in c("x", "n_inputs")) {
    testthat::expect_s3_class(st[[slot]], "tbl_df")
    testthat::expect_false(inherits(st[[slot]], "data.table"))
    testthat::expect_null(attr(st[[slot]], ".internal.selfref", exact = TRUE))
  }

  sr <- whep:::.nb_split_regime(
    w_dt,
    s_dt,
    .regime_key,
    area_cols = "bnf",
    yield_cols = "synthetic"
  )
  testthat::expect_s3_class(sr, "tbl_df")
  testthat::expect_false(inherits(sr, "data.table"))
  testthat::expect_null(attr(sr, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(w_dt, w_snap)
  testthat::expect_identical(l_dt, l_snap)
  testthat::expect_identical(s_dt, s_snap)
})

testthat::test_that("restricted provenance propagates through divergence diagnostic and regime split helpers (NBR-3)", {
  rr <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    year = 2010L,
    ratio = 1.5
  )
  rr_res <- whep::whep_carry_access(
    dplyr::mutate(rr, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  d_c <- whep::diagnose_regime_ratio_divergence(rr_res, rr)
  d_n <- whep::diagnose_regime_ratio_divergence(rr, rr_res)
  for (slot in c("summary", "by_group", "cells")) {
    testthat::expect_identical(
      whep::whep_data_access(d_c[[slot]]),
      "restricted"
    )
    testthat::expect_identical(
      whep::whep_data_access(d_n[[slot]]),
      "restricted"
    )
  }

  s_res <- whep::whep_carry_access(
    dplyr::mutate(.regime_shares(), data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  sr <- whep:::.nb_split_regime(
    .regime_rows(),
    s_res,
    .regime_key,
    area_cols = "bnf",
    yield_cols = "synthetic"
  )
  testthat::expect_identical(whep::whep_data_access(sr), "restricted")

  ni_res <- whep::whep_carry_access(
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      year = 2010L,
      fert_type = "synthetic",
      n_input_t = 100,
      data_access = "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  sb_none <- whep:::.nb_split_balance(
    ni_res,
    list(),
    .regime_key,
    "grid",
    "none"
  )
  testthat::expect_identical(whep::whep_data_access(sb_none$x), "restricted")
  testthat::expect_identical(
    whep::whep_data_access(sb_none$n_inputs),
    "restricted"
  )

  sb_split <- whep:::.nb_split_balance(
    ni_res,
    list(regime_shares = .regime_shares()),
    .regime_key,
    "grid",
    "yield_split"
  )
  testthat::expect_identical(whep::whep_data_access(sb_split$x), "restricted")
  testthat::expect_identical(
    whep::whep_data_access(sb_split$n_inputs),
    "restricted"
  )
})

testthat::test_that("diagnose_regime_ratio_divergence flags differing infinities and .nb_rescale_regime_area rejects negatives (NBR-4)", {
  c1 <- tibble::tibble(
    lon = c(0.25, 0.75, 1.25, 1.75),
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    year = 2010L,
    ratio = c(Inf, Inf, Inf, -Inf)
  )
  n1 <- tibble::tibble(
    lon = c(0.25, 0.75, 1.25, 1.75),
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_prod_code = 15L,
    year = 2010L,
    ratio = c(-Inf, NA_real_, Inf, -Inf)
  )
  d <- whep::diagnose_regime_ratio_divergence(c1, n1)
  testthat::expect_identical(d$summary$n_shared, 4L)
  testthat::expect_identical(d$summary$n_divergent, 2L)
  testthat::expect_identical(d$summary$n_na_mismatch, 1L)
  testthat::expect_identical(
    d$cells$divergent,
    c(TRUE, TRUE, FALSE, FALSE)
  )
  d_swap <- whep::diagnose_regime_ratio_divergence(n1, c1)
  testthat::expect_identical(d_swap$summary$n_divergent, 2L)
  testthat::expect_identical(d_swap$summary$n_na_mismatch, 1L)

  testthat::expect_error(
    whep:::.nb_rescale_regime_area(
      tibble::tibble(
        area_ha = 100,
        rainfed_share_ha = -10,
        irrigated_share_ha = 20
      )
    ),
    class = "whep_regime_area_range"
  )
  testthat::expect_error(
    whep:::.nb_rescale_regime_area(
      tibble::tibble(
        area_ha = 100,
        rainfed_share_ha = 10,
        irrigated_share_ha = Inf
      )
    ),
    class = "whep_regime_area_range"
  )
})

testthat::test_that("NaN regime areas and shares abort cleanly instead of coercing to rainfed", {
  testthat::expect_error(
    whep:::.nb_rescale_regime_area(
      tibble::tibble(
        area_ha = 100,
        rainfed_share_ha = NaN,
        irrigated_share_ha = 20
      )
    ),
    class = "whep_regime_area_range"
  )
  testthat::expect_error(
    whep:::.nb_rescale_regime_area(
      tibble::tibble(
        area_ha = 100,
        rainfed_share_ha = 20,
        irrigated_share_ha = NaN
      )
    ),
    class = "whep_regime_area_range"
  )

  # Genuine NA_real_ regime areas still propagate NA_real_ without aborting.
  na_area <- whep:::.nb_rescale_regime_area(
    tibble::tibble(
      area_ha = 100,
      rainfed_share_ha = NA_real_,
      irrigated_share_ha = 20
    )
  )
  testthat::expect_true(is.na(na_area$irrigated_ha))
  testthat::expect_true(is.na(na_area$rainfed_ha))

  x <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    synthetic = 100,
    bnf = 10,
    prod_n_t = 80
  )
  key <- c("lon", "lat", "polity_code", "item_cbs_code", "year")

  sh_nan_a <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    irrigated_area_share = NaN,
    irrigated_yield_share = 0.5
  )
  sh_nan_y <- dplyr::mutate(
    sh_nan_a,
    irrigated_area_share = 0.5,
    irrigated_yield_share = NaN
  )
  sh_nan_both <- dplyr::mutate(
    sh_nan_a,
    irrigated_area_share = NaN,
    irrigated_yield_share = NaN
  )

  for (sh_bad in list(sh_nan_a, sh_nan_y, sh_nan_both)) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep:::.nb_split_regime(
          x,
          sh_bad,
          key,
          area_cols = "bnf",
          yield_cols = c("synthetic", "prod_n_t")
        ),
        class = "whep_regime_share_range"
      )
    )
  }

  # Genuine NA_real_ shares still book wholly rainfed with no_regime_share.
  sh_na <- dplyr::mutate(
    sh_nan_a,
    irrigated_area_share = NA_real_,
    irrigated_yield_share = 0.5
  )
  out_na <- whep:::.nb_split_regime(
    x,
    sh_na,
    key,
    area_cols = "bnf",
    yield_cols = c("synthetic", "prod_n_t")
  )
  testthat::expect_identical(
    unique(out_na$method_regime_split),
    "no_regime_share"
  )
})
