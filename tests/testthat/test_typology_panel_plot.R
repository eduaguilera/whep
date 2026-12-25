# Fixtures mirror the runnable examples of the two exported panel
# functions: two provinces at two dates, enough to exercise all four
# indicator panels without touching a pin.

.indicators_panel_args <- function() {
  list(
    finn_data = tibble::tribble(
      ~year, ~province_name, ~finn_index,
      1960, "A", 0.12,
      1960, "B", 0.18,
      2000, "A", 0.07,
      2000, "B", 0.09
    ),
    n_prov_destiny = tibble::tribble(
      ~year, ~province_name, ~box, ~origin, ~destiny, ~mg_n,
      1960, "A", "Cropland", "Synthetic", "Cropland", 900,
      1960, "A", "Cropland", "Outside", "livestock_mono", 300,
      1960, "A", "Cropland", "Cropland", "population_food", 500,
      1960, "B", "Cropland", "Synthetic", "Cropland", 400,
      1960, "B", "Cropland", "Outside", "livestock_mono", 100,
      2000, "A", "Cropland", "Synthetic", "Cropland", 2600,
      2000, "A", "Cropland", "Outside", "livestock_mono", 1800,
      2000, "A", "Cropland", "Cropland", "population_food", 700,
      2000, "B", "Cropland", "Synthetic", "Cropland", 900,
      2000, "B", "Cropland", "Outside", "livestock_mono", 500
    ),
    area_df = tibble::tribble(
      ~year, ~province_name, ~area_ha,
      1960, "A", 10000,
      1960, "B", 8000,
      2000, "A", 9000,
      2000, "B", 7000
    ),
    typo_df = tibble::tribble(
      ~year, ~province_name, ~Typology_base,
      1960, "A", "Specialized cropping systems",
      1960, "B", "Semi-natural agroecosystems",
      2000, "A", "Specialized cropping systems",
      2000, "B", "Semi-natural agroecosystems"
    )
  )
}

.periods_panel_args <- function() {
  flows <- tibble::tribble(
    ~year, ~province_name, ~box, ~origin, ~destiny, ~mg_n,
    1865, "A", "Cropland", "Synthetic", "Cropland", 900,
    1865, "A", "Cropland", "Outside", "livestock_mono", 300,
    1865, "B", "Cropland", "Synthetic", "Cropland", 400,
    1965, "A", "Cropland", "Synthetic", "Cropland", 2600,
    1965, "A", "Cropland", "Outside", "livestock_mono", 1800,
    1965, "B", "Cropland", "Synthetic", "Cropland", 900
  )
  list(
    finn_data = tibble::tribble(
      ~year, ~province_name, ~finn_index,
      1865, "A", 0.12,
      1865, "B", 0.18,
      1965, "A", 0.07,
      1965, "B", 0.09
    ),
    n_prov_destiny = flows,
    n_nat_destiny = flows,
    panel_data = list(
      area_df = tibble::tribble(
        ~year, ~province_name, ~area_ha,
        1865, "A", 10000,
        1865, "B", 8000,
        1965, "A", 9000,
        1965, "B", 7000
      ),
      typo_df = tibble::tribble(
        ~year, ~province_name, ~Typology_base,
        1865, "A", "Specialized cropping systems",
        1865, "B", "Semi-natural agroecosystems",
        1965, "A", "Specialized cropping systems",
        1965, "B", "Semi-natural agroecosystems"
      )
    )
  )
}

.stub_check_installed <- function(record) {
  testthat::local_mocked_bindings(
    check_installed = function(pkg, ...) {
      record$pkg <- pkg
      cli::cli_abort("Stub guard.", class = "whep_test_stub_guard")
    },
    .package = "rlang",
    .env = parent.frame()
  )
}

test_that("indicators panel composes without patchwork attached", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")
  skip_if("package:patchwork" %in% search(), "patchwork is attached")

  panel <- rlang::exec(
    whep::plot_typology_indicators_panel,
    !!!.indicators_panel_args()
  )

  expect_s3_class(panel, "patchwork")
})

test_that("periods panel composes without patchwork attached", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")
  skip_if("package:patchwork" %in% search(), "patchwork is attached")

  panel <- rlang::exec(
    whep::plot_typology_periods_panel,
    !!!.periods_panel_args()
  )

  expect_s3_class(panel, "patchwork")
})

test_that("indicators panel checks its plotting packages up front", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")

  record <- new.env(parent = emptyenv())
  .stub_check_installed(record)

  expect_error(
    rlang::exec(
      whep::plot_typology_indicators_panel,
      !!!.indicators_panel_args()
    ),
    class = "whep_test_stub_guard"
  )
  expect_equal(record$pkg, c("ggplot2", "patchwork"))
})

test_that("periods panel checks its plotting packages up front", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")

  record <- new.env(parent = emptyenv())
  .stub_check_installed(record)

  expect_error(
    rlang::exec(whep::plot_typology_periods_panel, !!!.periods_panel_args()),
    class = "whep_test_stub_guard"
  )
  expect_equal(record$pkg, c("ggplot2", "patchwork"))
})


# .panel_area_df -----------------------------------------------------------

test_that(".panel_area_df sums total agricultural area, not cropland only", {
  # A province where semi-natural land dominates: if the denominator were
  # cropland-only (100 ha), a per-hectare indicator would be inflated
  # relative to using the full agricultural area (100 + 50 + 20 + 10 + 15 +
  # 5 = 200 ha, matching .calc_n_productivity_prov()'s agri_area_ha).
  npp_ygpit <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    2000, "A", "Cropland", 100,
    2000, "A", "Dehesa", 50,
    2000, "A", "Forest_high", 20,
    2000, "A", "Forest_low", 10,
    2000, "A", "Pasture_Shrubland", 15,
    2000, "A", "Other", 5
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(...) npp_ygpit
  )

  out <- whep:::.panel_area_df()

  expect_equal(out$area_ha, 200)
})

test_that(".panel_area_df excludes a non-agricultural LandUse category", {
  # A future npp_ygpit vintage might add a LandUse the N-productivity
  # indicator does not recognise as agricultural (e.g. "Urban"); the
  # denominator must not silently absorb it.
  npp_ygpit <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    2000, "A", "Cropland", 100,
    2000, "A", "Urban", 900
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(...) npp_ygpit
  )

  out <- whep:::.panel_area_df()

  expect_equal(out$area_ha, 100)
})


# .ext_dep_values / .pollution_values -------------------------------------

test_that(".ext_dep_values counts population_food_inedible on both sides", {
  # population_food_inedible is the remainder .split_food_inedible_loss()
  # (n_prov_destiny.R) split out of population_food; it must count on
  # whichever side (external/internal) its origin belongs to.
  flows <- tibble::tribble(
    ~year, ~province_name, ~origin, ~destiny, ~mg_n,
    2000, "A", "Outside", "population_food", 10,
    2000, "A", "Outside", "population_food_inedible", 5,
    2000, "A", "Cropland", "population_food", 20,
    2000, "A", "Cropland", "population_food_inedible", 10
  )

  out <- whep:::.ext_dep_values(flows)

  # ext_mg = 15 (10 + 5), int_mg = 30 (20 + 10); value = 15 / 45.
  expect_equal(out$value, 15 / 45)
})

test_that(".pollution_values counts population_food_inedible in soil_out and lv_out", {
  flows <- tibble::tribble(
    ~year, ~province_name, ~origin, ~destiny, ~mg_n,
    2000, "A", "Cropland", "population_food", 20,
    2000, "A", "Cropland", "population_food_inedible", 5,
    2000, "A", "Livestock", "population_food", 8,
    2000, "A", "Livestock", "population_food_inedible", 2
  )
  area_df <- tibble::tribble(
    ~year, ~province_name, ~area_ha,
    2000, "A", 100
  )

  out <- whep:::.pollution_values(flows, area_df)

  expect_equal(out$soil_out, 25)
  expect_equal(out$lv_out, 10)
})

# Edge cases, quantile names, DT immutability & provenance --------------------

test_that("panel plot helpers handle empty inputs, area-only rows, and quantile names", {
  args <- .indicators_panel_args()
  empty_flows <- args$n_prov_destiny[0L, ]
  expect_equal(nrow(whep:::.ext_dep_values(empty_flows)), 0L)
  expect_equal(
    nrow(whep:::.intensification_values(empty_flows, args$area_df)),
    0L
  )

  # Area-only province-year with zero flows still produces finite 0 surplus/ha.
  pol_zero <- whep:::.pollution_values(empty_flows, args$area_df)
  expect_equal(nrow(pol_zero), nrow(args$area_df))
  expect_true(all(pol_zero$value == 0))

  # .panel_typo_summary matches stats::quantile names ("25%", "75%") and values.
  df_vals <- tibble::tribble(
    ~year, ~province_name, ~value,
    2000,  "A",            10,
    2000,  "B",            20,
    2000,  "C",            40,
    2000,  "D",            NA_real_
  )
  typo_vals <- tibble::tibble(
    year = 2000,
    province_name = c("A", "B", "C", "D"),
    Typology_base = "Crop"
  )
  sm <- whep:::.panel_typo_summary(df_vals, typo_vals)
  expect_equal(sm$q25, stats::quantile(c(10, 20, 40), 0.25))
  expect_equal(sm$q75, stats::quantile(c(10, 20, 40), 0.75))
  expect_identical(names(sm$q25), "25%")
  expect_identical(names(sm$q75), "75%")

  sm0 <- whep:::.panel_typo_summary(df_vals[0L, ], typo_vals)
  expect_equal(nrow(sm0), 0L)
  expect_identical(names(sm0$q25), character(0L))
})

test_that("panel plot helpers preserve caller DT immutability and provenance", {
  args <- .indicators_panel_args()
  dt_fl <- data.table::as.data.table(args$n_prov_destiny)
  dt_ar <- data.table::as.data.table(args$area_df)
  snap_fl <- serialize(dt_fl, NULL)
  snap_ar <- serialize(dt_ar, NULL)

  pol <- whep:::.pollution_values(dt_fl, dt_ar)
  expect_identical(serialize(dt_fl, NULL), snap_fl)
  expect_identical(serialize(dt_ar, NULL), snap_ar)
  expect_null(attr(pol, ".internal.selfref"))
  pol_snap <- serialize(pol, NULL)
  data.table::setorderv(dt_fl, "mg_n")
  expect_identical(serialize(pol, NULL), pol_snap)

  restr_fl <- whep::whep_carry_access(
    args$n_prov_destiny |> dplyr::mutate(data_access = "restricted")
  )
  expect_equal(
    whep::whep_data_access(whep:::.ext_dep_values(restr_fl)),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(whep:::.pollution_values(restr_fl, args$area_df)),
    "restricted"
  )
  expect_equal(
    whep::whep_data_access(whep:::.intensification_values(
      restr_fl,
      args$area_df
    )),
    "restricted"
  )
})

# Indicator helpers: full flow accounting & edge cases -----------------------

test_that(".ext_dep_values classifies all external and internal origins and edge rows", {
  flows <- tibble::tribble(
    ~year, ~province_name, ~origin,                       ~destiny,                      ~mg_n,
    2000,  "Mix",          "Synthetic",                   "Cropland",                    10,
    2000,  "Mix",          "Fixation",                    "semi_natural_agroecosystems", 5,
    2000,  "Mix",          "Deposition",                  "Cropland",                    5,
    2000,  "Mix",          "Outside",                     "livestock_rum",               10,
    2000,  "Mix",          "Outside",                     "population_other_uses",       10,
    2000,  "Mix",          "Livestock",                   "Cropland",                    15,
    2000,  "Mix",          "People",                      "semi_natural_agroecosystems", 5,
    2000,  "Mix",          "Cropland",                    "livestock_mono",              20,
    2000,  "Mix",          "semi_natural_agroecosystems", "population_other_uses",       20,
    2000,  "Mix",          "Cropland",                    "export",                      999,
    2000,  "Mix",          "Cropland",                    "aquaculture",                 999,
    2000,  "Mix",          NA_character_,                 "Cropland",                    999,
    2000,  "ExtOnly",      "Synthetic",                   "Cropland",                    30,
    2000,  "IntOnly",      "Livestock",                   "Cropland",                    40,
    2000,  "ZeroTot",      "Synthetic",                   "Cropland",                    0
  )

  out <- whep:::.ext_dep_values(flows)

  # ZeroTot (0/0 = NaN) is filtered out; IntOnly is ordered after ext rows.
  expect_equal(out$province_name, c("ExtOnly", "Mix", "IntOnly"))
  expect_equal(out$ext_mg, c(30, 40, 0))
  expect_equal(out$int_mg, c(0, 60, 40))
  expect_equal(out$value, c(1, 0.4, 0))
  expect_true(all(out$value >= 0 & out$value <= 1))
  expect_equal(out$value, out$ext_mg / (out$ext_mg + out$int_mg))
})

test_that(".pollution_values computes all 4 balance components, priority, and filtering", {
  flows <- tibble::tribble(
    ~year, ~province_name, ~origin,     ~destiny,                      ~mg_n,
    2000,  "Full",         "Synthetic", "Cropland",                    50,
    2000,  "Full",         "Fixation",  "Cropland",                    10,
    2000,  "Full",         "Deposition", "Cropland",                   10,
    2000,  "Full",         "Livestock", "Cropland",                    20,
    2000,  "Full",         "People",    "Cropland",                    10,
    2000,  "Full",         "Synthetic", "semi_natural_agroecosystems", 99,
    2000,  "Full",         "Cropland",  "export",                      30,
    2000,  "Full",         "Cropland",  "livestock_rum",               20,
    2000,  "Full",         "Outside",   "livestock_mono",              40,
    2000,  "Full",         "Livestock", "livestock_mono",              99,
    2000,  "Full",         "Livestock", "semi_natural_agroecosystems", 10,
    2000,  "Full",         "Livestock", "export",                      5,
    2000,  "Mining",       "Cropland",  "population_food",             40,
    2000,  "LvInOnly",     "Outside",   "livestock_rum",               12,
    2000,  "LvOutOnly",    "Livestock", "population_other_uses",       8,
    2000,  "ZeroArea",     "Synthetic", "Cropland",                    10,
    2000,  "NoAreaRow",    "Synthetic", "Cropland",                    10
  )
  area_df <- tibble::tribble(
    ~year, ~province_name, ~area_ha,
    2000,  "AreaOnly",     1000,
    2000,  "Full",         1000,
    2000,  "Mining",       500,
    2000,  "LvInOnly",     400,
    2000,  "LvOutOnly",    200,
    2000,  "ZeroArea",     0
  )

  out <- whep:::.pollution_values(flows, area_df)

  # Priority ordering: soil_in (Full), soil_out (Mining), lv_in (LvInOnly),
  # lv_out (LvOutOnly), area-only (AreaOnly). ZeroArea and NoAreaRow dropped.
  expect_equal(
    out$province_name,
    c("Full", "Mining", "LvInOnly", "LvOutOnly", "AreaOnly")
  )

  full <- out[out$province_name == "Full", ]
  expect_equal(full$soil_in, 100)
  expect_equal(full$soil_out, 50)
  # lv_in counts Cropland->livestock_rum (20) + Outside->livestock_mono (40)
  expect_equal(full$lv_in, 60)
  # lv_out counts Livestock->Cropland (20) + semi_natural (10) + export (5)
  expect_equal(full$lv_out, 35)
  expect_equal(full$surplus_mg, (100 - 50) + (60 - 35))
  expect_equal(full$value, 75 * 1000 / 1000)

  # Negative surplus (soil mining) is preserved.
  expect_equal(out$value[out$province_name == "Mining"], -40 * 1000 / 500)
  expect_equal(out$value[out$province_name == "AreaOnly"], 0)

  # All-zero areas return 0-row tibble with complete schema.
  zero_areas <- tibble::tribble(~year, ~province_name, ~area_ha, 2000, "Full", 0)
  out_zero <- whep:::.pollution_values(flows, zero_areas)
  expect_equal(nrow(out_zero), 0L)
  expect_named(
    out_zero,
    c(
      "year",
      "province_name",
      "soil_in",
      "soil_out",
      "lv_in",
      "lv_out",
      "area_ha",
      "surplus_mg",
      "value"
    )
  )
})

test_that(".intensification_values sums synthetic + imported feed per ha and drops invalid rows", {
  flows <- tibble::tribble(
    ~year, ~province_name, ~origin,     ~destiny,                      ~mg_n,
    2010,  "Z",            "Synthetic", "Cropland",                    20,
    2010,  "Z",            "Synthetic", "semi_natural_agroecosystems", 10,
    2010,  "Z",            "Outside",   "livestock_rum",               15,
    2010,  "Z",            "Outside",   "livestock_mono",              5,
    2010,  "Z",            "Fixation",  "Cropland",                    99,
    2010,  "Z",            "Livestock", "Cropland",                    99,
    2010,  "Z",            "Outside",   "population_food",             99,
    2010,  "Z",            "Cropland",  "livestock_rum",               99,
    2000,  "A",            "Synthetic", "Cropland",                    12,
    2000,  "ZeroHa",       "Synthetic", "Cropland",                    12,
    2000,  "NoArea",       "Synthetic", "Cropland",                    12
  )
  area_df <- tibble::tribble(
    ~year, ~province_name, ~area_ha,
    2000,  "A",            600,
    2010,  "Z",            1000,
    2000,  "ZeroHa",       0
  )

  out <- whep:::.intensification_values(flows, area_df)

  expect_equal(out$year, c(2000, 2010))
  expect_equal(out$province_name, c("A", "Z"))
  expect_equal(out$intens_mg, c(12, 50))
  expect_equal(out$value, c(12 * 1000 / 600, 50 * 1000 / 1000))
})

# Data-prep & quantile helpers -----------------------------------------------

test_that(".panel_area_df handles lowercase columns, NA areas, empty matches, and provenance", {
  raw_lower <- tibble::tribble(
    ~year, ~province_name, ~landuse,   ~area_ygpit_ha, ~data_access,
    2010,  "Z",            "Cropland", 100,            "restricted",
    2010,  "Z",            "Dehesa",   NA_real_,       "restricted",
    2000,  "A",            "Other",    50,             "restricted"
  ) |>
    whep::whep_carry_access()
  testthat::local_mocked_bindings(whep_read_file = function(...) raw_lower)

  out <- whep:::.panel_area_df()
  expect_equal(out$year, c(2000, 2010))
  expect_equal(out$province_name, c("A", "Z"))
  expect_equal(out$area_ha, c(50, 100))
  expect_identical(whep::whep_data_access(out), "restricted")

  raw_none <- tibble::tribble(
    ~Year, ~Province_name, ~LandUse, ~Area_ygpit_ha,
    2000,  "A",            "Urban",  100
  )
  testthat::local_mocked_bindings(whep_read_file = function(...) raw_none)
  out_empty <- whep:::.panel_area_df()
  expect_equal(nrow(out_empty), 0L)
  expect_named(out_empty, c("year", "province_name", "area_ha"))
})

test_that(".panel_typology_df strips intensity suffixes via create_typo_ts_plot", {
  mock_ts <- tibble::tribble(
    ~year, ~province_name, ~Typology_base,                                      ~extra,
    2000,  "A",            "Specialized cropping systems (intensive)",          1,
    2000,  "B",            "Connected crop-livestock systems (extensive)",      2,
    2000,  "C",            "Semi-natural agroecosystems",                       3
  )
  testthat::local_mocked_bindings(create_typo_ts_plot = function() mock_ts)

  out <- whep:::.panel_typology_df()
  expect_named(out, c("year", "province_name", "Typology_base"))
  expect_equal(
    out$Typology_base,
    c(
      "Specialized cropping systems",
      "Connected crop-livestock systems",
      "Semi-natural agroecosystems"
    )
  )
})

test_that(".national_area_df, .fci_values, and .panel_national_context compute national context", {
  area_df <- tibble::tribble(
    ~year, ~province_name, ~area_ha,
    1960,  "A",            100,
    1960,  "B",            250,
    2000,  "A",            300
  )
  restr_area <- whep::whep_carry_access(
    area_df |> dplyr::mutate(data_access = "restricted")
  )

  nat_area <- whep:::.national_area_df(restr_area)
  expect_equal(nat_area$year, c(1960, 2000))
  expect_equal(nat_area$area_ha, c(350, 300))
  expect_equal(nat_area$province_name, c("Spain", "Spain"))
  expect_identical(whep::whep_data_access(nat_area), "restricted")

  empty_nat <- whep:::.national_area_df(area_df[0L, ])
  expect_equal(nrow(empty_nat), 0L)
  expect_type(empty_nat$province_name, "character")

  fci <- whep:::.fci_values(tibble::tibble(
    year = c("1960", "2000"),
    province_name = c("Spain", "Spain"),
    finn_index = c(0.15, 0.08)
  ))
  expect_type(fci$year, "double")
  expect_equal(fci$value, c(0.15, 0.08))

  mock_finn <- tibble::tibble(
    year = 1960,
    province_name = "Spain",
    finn_index = 0.2
  )
  testthat::local_mocked_bindings(create_finn_indicator = function(x) mock_finn)
  ctx <- whep:::.panel_national_context(
    .periods_panel_args()$n_nat_destiny,
    area_df
  )
  expect_named(ctx, c("flows", "area_df", "finn"))
  expect_equal(ctx$area_df$area_ha, c(350, 300))
  expect_identical(ctx$finn, mock_finn)
})

test_that(".panel_inner_join_typo and .panel_typo_summary match stats::quantile across sample sizes", {
  # Integer vs double year coercion, NA filtering, and quantile parity across
  # n = 1, n = 2, n = 4 (with ties), and n = 5 unsorted observations.
  df <- tibble::tibble(
    year = c(rep(2000L, 12L), 2010L),
    province_name = c(
      "P1",
      "P2",
      "P3",
      "P4",
      "P5",
      "P6",
      "P7",
      "P8",
      "P9",
      "P10",
      "P11",
      "P12",
      "P1"
    ),
    value = c(
      42,
      10,
      30,
      5,
      5,
      15,
      15,
      90,
      10,
      50,
      30,
      70,
      NA_real_
    )
  )
  typo_df <- tibble::tibble(
    year = c(rep(2000, 12L), 2010),
    province_name = df$province_name,
    Typology_base = c(
      "N1",
      "N2",
      "N2",
      "N4_tie",
      "N4_tie",
      "N4_tie",
      "N4_tie",
      "N5",
      "N5",
      "N5",
      "N5",
      "N5",
      "N1"
    )
  ) |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()

  joined <- whep:::.panel_inner_join_typo(df, typo_df)
  expect_equal(nrow(joined), 12L)
  expect_false(any(is.na(joined$value)))

  sm <- whep:::.panel_typo_summary(df, typo_df)
  expect_identical(whep::whep_data_access(sm), "restricted")

  groups <- list(
    N1 = 42,
    N2 = c(10, 30),
    N4_tie = c(5, 5, 15, 15),
    N5 = c(90, 10, 50, 30, 70)
  )
  for (nm in names(groups)) {
    row <- sm[sm$Typology_base == nm, ]
    vals <- groups[[nm]]
    expect_equal(row$mean_val, mean(vals))
    expect_equal(row$q25, stats::quantile(vals, 0.25))
    expect_equal(row$q75, stats::quantile(vals, 0.75))
  }
})

# Plot & layout options ------------------------------------------------------

test_that(".panel_ts_plot handles pct_axis, ylim, and unbounded scales", {
  skip_if_not_installed("ggplot2")

  summary_df <- tibble::tribble(
    ~year, ~Typology_base,                 ~mean_val, ~q25, ~q75,
    1960,  "Specialized cropping systems", 0.30,      0.20, 0.40,
    2000,  "Specialized cropping systems", 0.55,      0.45, 0.65
  )
  colors <- whep:::.finn_typology_colors()
  periods <- c(1860, 1925, 1960, 2013)

  p_pct <- whep:::.panel_ts_plot(
    summary_df,
    "External N dependency",
    colors,
    periods,
    pct_axis = TRUE
  )
  p_ylim <- whep:::.panel_ts_plot(
    summary_df,
    "N surplus",
    colors,
    periods,
    ylim = c(0, 60)
  )
  p_free <- whep:::.panel_ts_plot(summary_df, "FCI", colors, periods)

  b_pct <- ggplot2::ggplot_build(p_pct)
  b_ylim <- ggplot2::ggplot_build(p_ylim)
  b_free <- ggplot2::ggplot_build(p_free)

  expect_equal(b_pct$layout$panel_scales_y[[1L]]$limits, c(0, 1))
  expect_equal(b_ylim$layout$panel_scales_y[[1L]]$limits, c(0, 60))
  expect_null(b_free$layout$panel_scales_y[[1L]]$limits)

  geoms <- vapply(p_pct$layers, \(l) class(l$geom)[1L], character(1L))
  expect_true(all(c("GeomRibbon", "GeomLine", "GeomVline") %in% geoms))
})

test_that(".spain_period_means and .panel_periods_plot handle national overlay and row themes", {
  skip_if_not_installed("ggplot2")

  ranges <- whep:::.fci_period_ranges()
  order_with_spain <- c(whep:::.fci_typology_order(), "Spain (national)")

  expect_null(whep:::.spain_period_means(NULL, ranges, order_with_spain))

  spain_vals <- tibble::tribble(
    ~year, ~value,
    1860,  0.20,
    1870,  0.40,
    1900,  0.99,
    1965,  0.60,
    1968,  NA_real_
  )
  sm <- whep:::.spain_period_means(spain_vals, ranges, order_with_spain)
  expect_equal(as.character(sm$period_label), c("1860-1870", "1960-1970"))
  expect_equal(sm$value, c(0.30, 0.60))
  expect_identical(levels(sm$period_label), ranges$period_label)
  expect_identical(unique(as.character(sm$Typology_base)), "Spain (national)")

  df <- tibble::tribble(
    ~year, ~province_name, ~value,
    1865,  "A",            0.25,
    1965,  "A",            0.55
  )
  typo_df <- tibble::tribble(
    ~year, ~province_name, ~Typology_base,
    1865,  "A",            "Specialized cropping systems",
    1965,  "A",            "Specialized cropping systems"
  )
  colors <- whep:::.finn_typology_colors()

  # Without national overlay: boxplot + jitter (2 layers), blank x labels/ticks.
  p_top <- whep:::.panel_periods_plot(
    df,
    typo_df,
    colors,
    "Ext dep",
    list(pct_axis = TRUE, top_row = TRUE, spain_values = NULL)
  )
  expect_length(p_top$layers, 2L)
  expect_s3_class(p_top$theme$axis.text.x, "element_blank")
  expect_s3_class(p_top$theme$axis.ticks.x, "element_blank")
  expect_no_error(ggplot2::ggplot_build(p_top))

  # With national overlay: adds 3rd layer (black diamond, shape 18), hides strips.
  p_bot <- whep:::.panel_periods_plot(
    df,
    typo_df,
    colors,
    "N surplus",
    list(ylim = c(0, 60), top_row = FALSE, spain_values = spain_vals)
  )
  expect_length(p_bot$layers, 3L)
  pt_layer <- p_bot$layers[[3L]]
  expect_equal(pt_layer$aes_params$shape, 18)
  expect_equal(pt_layer$aes_params$colour, "black")
  expect_s3_class(p_bot$theme$strip.text, "element_blank")
  expect_s3_class(p_bot$theme$strip.background, "element_blank")
  expect_no_error(ggplot2::ggplot_build(p_bot))
})

test_that("period sub-panel helpers work both with and without national context", {
  skip_if_not_installed("ggplot2")

  flows <- tibble::tribble(
    ~year, ~province_name, ~box,       ~origin,     ~destiny,          ~mg_n,
    1865,  "A",            "Cropland", "Synthetic", "Cropland",        150,
    1865,  "A",            "Cropland", "Outside",   "livestock_mono",  50,
    1865,  "A",            "Cropland", "Cropland",  "population_food", 60,
    1865,  "B",            "Cropland", "Synthetic", "Cropland",        80,
    1965,  "A",            "Cropland", "Synthetic", "Cropland",        250,
    1965,  "A",            "Cropland", "Outside",   "livestock_mono",  100,
    1965,  "A",            "Cropland", "Cropland",  "population_food", 80,
    1965,  "B",            "Cropland", "Synthetic", "Cropland",        120
  )
  area_df <- tibble::tribble(
    ~year, ~province_name, ~area_ha,
    1865,  "A",            10000,
    1865,  "B",            8000,
    1965,  "A",            9000,
    1965,  "B",            7000
  )
  typo_df <- tibble::tribble(
    ~year, ~province_name, ~Typology_base,
    1865,  "A",            "Specialized cropping systems",
    1865,  "B",            "Semi-natural agroecosystems",
    1965,  "A",            "Specialized cropping systems",
    1965,  "B",            "Semi-natural agroecosystems"
  )
  finn_data <- tibble::tribble(
    ~year, ~province_name, ~finn_index,
    1865,  "A",            0.12,
    1865,  "B",            0.18,
    1965,  "A",            0.07,
    1965,  "B",            0.09
  )
  colors <- whep:::.finn_typology_colors()

  p_ext <- whep:::.panel_ext_dep_periods(flows, typo_df, colors)
  p_fci <- whep:::.panel_fci_periods(finn_data, typo_df, colors)
  p_pol <- whep:::.panel_pollution_periods(flows, area_df, typo_df, colors)
  p_int <- whep:::.panel_intensification_periods(
    flows,
    area_df,
    typo_df,
    colors
  )

  for (p in list(p_ext, p_fci, p_pol, p_int)) {
    expect_s3_class(p, "ggplot")
    expect_no_error(ggplot2::ggplot_build(p))
  }
})

test_that("exported panel functions render single-typology, empty, and NULL-arg defaults", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")

  # Keep per-hectare N flows inside [0, 60] kg N/ha so plots draw cleanly.
  flows <- tibble::tribble(
    ~year, ~province_name, ~box,       ~origin,     ~destiny,          ~mg_n,
    1865,  "A",            "Cropland", "Synthetic", "Cropland",        150,
    1865,  "A",            "Cropland", "Outside",   "livestock_mono",  50,
    1865,  "A",            "Cropland", "Cropland",  "population_food", 60,
    1865,  "B",            "Cropland", "Synthetic", "Cropland",        80,
    1865,  "B",            "Cropland", "Outside",   "livestock_mono",  20,
    1865,  "B",            "Cropland", "Cropland",  "population_food", 40,
    1965,  "A",            "Cropland", "Synthetic", "Cropland",        250,
    1965,  "A",            "Cropland", "Outside",   "livestock_mono",  100,
    1965,  "A",            "Cropland", "Cropland",  "population_food", 80,
    1965,  "B",            "Cropland", "Synthetic", "Cropland",        120,
    1965,  "B",            "Cropland", "Outside",   "livestock_mono",  40,
    1965,  "B",            "Cropland", "Cropland",  "population_food", 60
  )
  area_df <- tibble::tribble(
    ~year, ~province_name, ~area_ha,
    1865,  "A",            10000,
    1865,  "B",            8000,
    1965,  "A",            9000,
    1965,  "B",            7000
  )
  typo_multi <- tibble::tribble(
    ~year, ~province_name, ~Typology_base,
    1865,  "A",            "Specialized cropping systems",
    1865,  "B",            "Semi-natural agroecosystems",
    1965,  "A",            "Specialized cropping systems",
    1965,  "B",            "Semi-natural agroecosystems"
  )
  typo_single <- dplyr::mutate(
    typo_multi,
    Typology_base = "Specialized cropping systems"
  )
  finn_data <- tibble::tribble(
    ~year, ~province_name, ~finn_index,
    1865,  "A",            0.12,
    1865,  "B",            0.18,
    1965,  "A",            0.07,
    1965,  "B",            0.09
  )

  # National flows use province_name = "Spain" and a small circular loop so
  # create_finn_indicator() and .national_area_df() produce finite values.
  nat_flows <- tibble::tribble(
    ~year, ~province_name, ~box,        ~origin,     ~destiny,          ~mg_n,
    1865,  "Spain",        "Cropland",  "Synthetic", "Cropland",        200,
    1865,  "Spain",        "Cropland",  "Cropland",  "livestock_rum",   80,
    1865,  "Spain",        "Livestock", "Livestock", "Cropland",        40,
    1865,  "Spain",        "Cropland",  "Cropland",  "population_food", 60,
    1965,  "Spain",        "Cropland",  "Synthetic", "Cropland",        320,
    1965,  "Spain",        "Cropland",  "Cropland",  "livestock_rum",   100,
    1965,  "Spain",        "Livestock", "Livestock", "Cropland",        50,
    1965,  "Spain",        "Cropland",  "Cropland",  "population_food", 90
  )

  withr::local_pdf(NULL)

  # Single-typology layout renders cleanly for both indicators and periods.
  p_ind_single <- whep::plot_typology_indicators_panel(
    finn_data = finn_data,
    n_prov_destiny = flows,
    area_df = area_df,
    typo_df = typo_single
  )
  expect_s3_class(p_ind_single, "patchwork")
  expect_identical(
    p_ind_single$patches$annotation$caption,
    whep:::.typology_facet_caption()
  )
  expect_no_error(print(p_ind_single))

  p_per_single <- whep::plot_typology_periods_panel(
    finn_data = finn_data,
    n_prov_destiny = flows,
    n_nat_destiny = nat_flows,
    panel_data = list(area_df = area_df, typo_df = typo_single)
  )
  expect_s3_class(p_per_single, "patchwork")
  expect_identical(
    p_per_single$patches$annotation$caption,
    whep:::.typology_facet_caption()
  )
  expect_no_error(print(p_per_single))

  # Empty flows in indicators panel still compose and draw without crashing.
  p_ind_empty <- whep::plot_typology_indicators_panel(
    finn_data = finn_data[0L, ],
    n_prov_destiny = flows[0L, ],
    area_df = area_df,
    typo_df = typo_multi
  )
  expect_s3_class(p_ind_empty, "patchwork")
  expect_no_error(suppressWarnings(print(p_ind_empty)))

  # NULL-argument auto-loading branches work cleanly with mocked loaders.
  nat_finn <- tibble::tribble(
    ~year, ~province_name, ~finn_index,
    1865,  "Spain",        0.15,
    1965,  "Spain",        0.08
  )
  testthat::local_mocked_bindings(
    create_n_prov_destiny = function() flows,
    create_finn_indicator = function(x) {
      if (any(x$province_name == "Spain")) nat_finn else finn_data
    },
    create_n_nat_destiny = function() nat_flows,
    .panel_area_df = function() area_df,
    .panel_typology_df = function() typo_multi
  )
  p_ind_auto <- whep::plot_typology_indicators_panel()
  p_per_auto <- whep::plot_typology_periods_panel()
  p_per_partial <- whep::plot_typology_periods_panel(
    panel_data = list(area_df = area_df)
  )

  expect_s3_class(p_ind_auto, "patchwork")
  expect_s3_class(p_per_auto, "patchwork")
  expect_s3_class(p_per_partial, "patchwork")
  expect_no_error(print(p_ind_auto))
  expect_no_error(print(p_per_auto))
})

test_that(".panel_periods_plot and plot_typology_periods_panel build cleanly with 0 rows in reference periods", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")

  # All observations fall outside the four reference windows (year 1900 only).
  df_out <- tibble::tribble(
    ~year, ~province_name, ~value,
    1900,  "A",            0.25
  )
  typo_out <- tibble::tribble(
    ~year, ~province_name, ~Typology_base,
    1900,  "A",            "Specialized cropping systems"
  )
  spain_out <- tibble::tribble(~year, ~value, 1900, 0.30)
  colors <- whep:::.finn_typology_colors()

  # Empty province_means with NULL spain_values must build cleanly.
  p_empty_null <- whep:::.panel_periods_plot(
    df_out,
    typo_out,
    colors,
    "Ext dep",
    list(pct_axis = TRUE, top_row = TRUE, spain_values = NULL)
  )
  expect_no_warning(
    b_empty_null <- ggplot2::ggplot_build(p_empty_null)
  )
  expect_equal(nrow(b_empty_null$layout$layout), 5L)

  # Empty province_means with empty spain_means also builds without error.
  p_empty_spain <- whep:::.panel_periods_plot(
    df_out,
    typo_out,
    colors,
    "Ext dep",
    list(pct_axis = TRUE, top_row = FALSE, spain_values = spain_out)
  )
  expect_no_warning(
    b_empty_spain <- ggplot2::ggplot_build(p_empty_spain)
  )
  expect_equal(nrow(b_empty_spain$layout$layout), 6L)

  # Non-empty plot behavior is unchanged: single-typology data keeps 1 facet.
  df_one <- tibble::tribble(~year, ~province_name, ~value, 1865, "A", 0.25)
  typo_one <- tibble::tribble(
    ~year, ~province_name, ~Typology_base,
    1865,  "A",            "Specialized cropping systems"
  )
  p_one <- whep:::.panel_periods_plot(
    df_one,
    typo_one,
    colors,
    "Ext dep",
    list(spain_values = NULL)
  )
  b_one <- ggplot2::ggplot_build(p_one)
  expect_equal(nrow(b_one$layout$layout), 1L)

  # End-to-end exported plot_typology_periods_panel() with out-of-window data.
  flows_out <- tibble::tribble(
    ~year, ~province_name, ~box,       ~origin,     ~destiny,          ~mg_n,
    1900,  "A",            "Cropland", "Synthetic", "Cropland",        150,
    1900,  "A",            "Cropland", "Cropland",  "population_food", 60
  )
  nat_out <- tibble::tribble(
    ~year, ~province_name, ~box,        ~origin,     ~destiny,          ~mg_n,
    1900,  "Spain",        "Cropland",  "Synthetic", "Cropland",        200,
    1900,  "Spain",        "Cropland",  "Cropland",  "livestock_rum",   80,
    1900,  "Spain",        "Livestock", "Livestock", "Cropland",        40,
    1900,  "Spain",        "Cropland",  "Cropland",  "population_food", 60
  )
  area_out <- tibble::tribble(~year, ~province_name, ~area_ha, 1900, "A", 10000)
  finn_out <- tibble::tribble(
    ~year, ~province_name, ~finn_index,
    1900,  "A",            0.12
  )

  p_panel_out <- whep::plot_typology_periods_panel(
    finn_data = finn_out,
    n_prov_destiny = flows_out,
    n_nat_destiny = nat_out,
    panel_data = list(area_df = area_out, typo_df = typo_out)
  )
  expect_s3_class(p_panel_out, "patchwork")
  withr::local_pdf(NULL)
  expect_no_error(print(p_panel_out))
})
