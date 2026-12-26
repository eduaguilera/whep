# Offline regression tests for mechanical bugs in domain validation scripts.
# Every test locates its script under validation/ (which is in .Rbuildignore)
# and skips cleanly when running against a built tarball.

.val_script_env <- function(file) {
  p <- testthat::test_path("..", "..", "validation", file)
  testthat::skip_if_not(
    file.exists(p),
    "validation/ is excluded from built package"
  )
  env <- new.env(parent = globalenv())
  source(p, local = env)
  env
}

# ---- 1. admin_drift_tvd.R --------------------------------------------------

test_that("admin_drift_tvd .adt_mode handles empty and all-NA vectors", {
  env <- .val_script_env("admin_drift_tvd.R")

  testthat::expect_identical(env$.adt_mode(character()), NA_character_)
  testthat::expect_identical(
    env$.adt_mode(c(NA_character_, NA_character_)),
    NA_character_
  )
  testthat::expect_identical(env$.adt_mode(c("b", "a", "b")), "b")
})

test_that("admin_drift_tvd adt_judge matches both-NA cells and checks keys", {
  env <- .val_script_env("admin_drift_tvd.R")

  measured <- tibble::tribble(
    ~key, ~n, ~p50, ~max_item,
    "srcA|area", 0L, NA_real_, NA_character_
  )
  recorded <- list(
    "srcA|area" = list(n = 0L, p50 = NULL, max_item = NULL),
    "srcB|area" = list(n = 3L, p50 = 0.1, max_item = "Wheat")
  )

  out <- env$adt_judge(measured, recorded, c("p50", "n"), "max_item")
  row_a <- dplyr::filter(out, .data$key == "srcA|area")
  row_b <- dplyr::filter(out, .data$key == "srcB|area")

  testthat::expect_false(row_a$fail)
  testthat::expect_identical(row_a$why, "")
  testthat::expect_true(row_b$fail)
  testthat::expect_identical(row_b$why, "recorded row no longer measured")
})

test_that("admin_drift_tvd adt_aggregate handles all-NA tvd_pct", {
  env <- .val_script_env("admin_drift_tvd.R")

  per_item <- tibble::tribble(
    ~country_clean, ~indicator, ~ref_year, ~year, ~item_clean, ~n_units, ~total_year, ~tvd_pct,
    "Spain",        "area",     2000L,     1961L, "Wheat",     5L,       100,         NA_real_
  )
  out <- env$adt_aggregate(per_item)
  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_true(is.na(out$max_item))
  testthat::expect_true(is.na(out$max_tvd))
})

test_that("admin_drift_tvd .adt_parse_perturb rejects NA and non-positive", {
  env <- .val_script_env("admin_drift_tvd.R")

  testthat::expect_error(env$.adt_parse_perturb("bad"))
  testthat::expect_error(env$.adt_parse_perturb("0"))
  testthat::expect_equal(env$.adt_parse_perturb("1.2"), 1.2)
})

# ---- 2. admin_seam_gate.R --------------------------------------------------

test_that("admin_seam_gate asg_judge flags dropped rows when measured empty", {
  env <- .val_script_env("admin_seam_gate.R")

  empty <- tibble::tibble(
    key = character(),
    n_gates = integer(),
    n_failing = integer()
  )
  recorded <- list(
    "110" = list(n_gates = 2L, n_failing = 0L),
    "203" = list(n_gates = 1L, n_failing = 0L)
  )

  out <- env$asg_judge(empty, recorded, c("n_gates", "n_failing"))
  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_true(all(out$fail))
  testthat::expect_true(all(out$why == "recorded row no longer measured"))
})

test_that("admin_seam_gate asg_judge matches both-NA vacuous rows", {
  env <- .val_script_env("admin_seam_gate.R")

  measured <- tibble::tribble(
    ~key,                            ~n_pairs, ~frac_beyond,
    "110|1|vacuous_by_construction", 5L,       NA_real_
  )
  recorded <- list(
    "110|1|vacuous_by_construction" = list(n_pairs = 5L, frac_beyond = NULL)
  )

  out <- env$asg_judge(measured, recorded, c("frac_beyond", "n_pairs"))
  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_false(out$fail)
  testthat::expect_identical(out$why, "")
})

test_that("admin_seam_gate config parsers reject NA and negative values", {
  env <- .val_script_env("admin_seam_gate.R")

  testthat::expect_error(env$.asg_parse_perturb("bad"))
  testthat::expect_error(env$.asg_parse_window("-1"))
  testthat::expect_error(env$.asg_parse_window("bad"))
})

# ---- 3. food_protein_density.R ---------------------------------------------

test_that("food_protein_density .fpd_parse_args handles --write without year", {
  env <- .val_script_env("food_protein_density.R")

  res1 <- env$.fpd_parse_args(c("--write"))
  testthat::expect_identical(res1$year, 2010L)
  testthat::expect_true(res1$write_fixture)

  res2 <- env$.fpd_parse_args(c("--write", "2015"))
  testthat::expect_identical(res2$year, 2015L)
  testthat::expect_true(res2$write_fixture)

  testthat::expect_error(env$.fpd_parse_args(c("notayear")))
})

test_that("food_protein_density handles missing pivoted cols and empty wheat", {
  env <- .val_script_env("food_protein_density.R")

  raw_only_prot <- tibble::tibble(
    Year = 2010L,
    `Element Code` = 671L,
    `Area Code` = 203L,
    `Item Code` = 2511L,
    Value = 100
  )
  oracle <- env$.fpd_compute_oracle(raw_only_prot, 2010L, min_countries = 1L)
  testthat::expect_equal(nrow(oracle), 0L)

  metric <- env$.fpd_format_metric(
    paired = tibble::tibble(item_cbs_code = integer(), ratio = numeric()),
    out_of_band = tibble::tibble(item_cbs_code = integer()),
    wheat = tibble::tibble(item_cbs_code = integer(), ratio = numeric())
  )
  testthat::expect_length(metric, 1L)
  testthat::expect_match(metric, "^METRIC items=0 out_of_band=0 wheat_ratio=NA")
})

# ---- 4. gaez_potential.R ---------------------------------------------------

test_that("gaez_potential aborts on empty ceiling and failed downloads", {
  env <- .val_script_env("gaez_potential.R")

  cells <- data.table::data.table(
    area_code = 1L,
    lon = 0.25,
    lat = 0.25,
    potential = 1.5
  )
  iso <- data.table::data.table(area_code = 1L, area_iso3 = "AAA")
  testthat::expect_error(env$.gaez_country_ceiling(cells, iso))

  tmp_dir <- withr::local_tempdir()
  fail_dl <- function(url, destfile, mode, quiet) {
    writeLines("partial", destfile)
    1L
  }
  testthat::expect_error(
    suppressMessages(env$.gaez_layer(
      "data/fake.tif",
      out_dir = tmp_dir,
      downloader = fail_dl
    ))
  )
  testthat::expect_false(file.exists(file.path(tmp_dir, "fake.tif")))

  withr::local_envvar(
    WHEP_COUNTRY_GRID_PATH = file.path(tmp_dir, "missing.parquet")
  )
  testthat::expect_error(env$.gaez_resolve_grid_path())
})

# ---- 5. japan_pilot.R ------------------------------------------------------

test_that("japan_pilot jp_prescan and rows handle zero national area", {
  env <- .val_script_env("japan_pilot.R")

  shares <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~level_polity_code, ~value,
    110L,       27L,             2000L, "JPN-A",            100,
    110L,       27L,             2001L, "JPN-A",            100
  )
  national <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~harvested_area_ha,
    110L,       27L,             2000L, 100,
    110L,       27L,             2001L, 0
  )
  valid <- tibble::tribble(
    ~year, ~n_units_valid,
    2000L, 1L,
    2001L, 0L
  )

  ps <- env$jp_prescan(shares, national, valid)
  rows <- env$jp_prescan_rows(ps)
  testthat::expect_false(anyNA(ps$breaches_both))
  testthat::expect_false(anyNA(ps$refused))
  testthat::expect_false(anyNA(rows$n_breaching))
  testthat::expect_false(anyNA(rows$n_refused))
  testthat::expect_true(is.finite(rows$median_disc_frac))
})

test_that("japan_pilot empty summaries and jp_item_rows handle NAs safely", {
  env <- .val_script_env("japan_pilot.R")

  testthat::expect_identical(env$.jp_worst_disc_frac(numeric()), NA_real_)
  testthat::expect_identical(
    env$.jp_worst_disc_frac(c(NA_real_, NA_real_)),
    NA_real_
  )
  testthat::expect_identical(env$.jp_max_int(integer()), 0L)

  groups <- tibble::tribble(
    ~item_prod_code, ~coverage, ~discrepancy_frac, ~beyond_tolerance,
    27L,             1.0,       0.02,              FALSE,
    27L,             1.0,       NA_real_,          NA
  )
  breach <- tibble::tibble(
    item_prod_code = integer(),
    in_force = logical(),
    over_ha = numeric()
  )
  targets <- tibble::tribble(~item_prod_code, ~target_ha, 27L, 500)
  out <- env$jp_item_rows(groups, breach, targets)
  testthat::expect_equal(out$max_abs_disc_frac, 0.02)

  withr::local_envvar(VAL_JP_YEARS = "2000,bad", VAL_JP_ITEMS = "bad")
  testthat::expect_error(env$.jp_years())
  testthat::expect_error(env$.jp_items())
})

# ---- 6. livestock_country_heads.R ------------------------------------------

test_that("livestock_country_heads rejects empty join and invalid config", {
  env <- .val_script_env("livestock_country_heads.R")

  testthat::expect_error(env$.lh_parse_config("", "1e-6"))
  testthat::expect_error(env$.lh_parse_config("2010,bad", "1e-6"))
  testthat::expect_error(env$.lh_parse_config("2010", ""))
  testthat::expect_error(env$.lh_parse_config("2010", "-0.1"))

  empty_p <- tibble::tibble(
    year = integer(),
    species_group = character(),
    production = numeric()
  )
  empty_pin <- tibble::tibble(
    year = integer(),
    species_group = character(),
    pin = numeric()
  )
  testthat::expect_error(env$.lh_compare_heads(empty_p, empty_pin, 1e-6))

  zero_p <- tibble::tribble(
    ~year, ~species_group, ~production,
    2010L, "cattle",       0
  )
  zero_pin <- tibble::tribble(
    ~year, ~species_group, ~pin,
    2010L, "cattle",       10
  )
  cmp <- env$.lh_compare_heads(zero_p, zero_pin, 1e-6)
  testthat::expect_equal(nrow(cmp$off), 1L)
})

# ---- 7. lpjml_faostat_crops.R ----------------------------------------------

test_that("lpjml_faostat_crops has no hardcoded user paths and flags NaN", {
  p <- testthat::test_path("..", "..", "validation", "lpjml_faostat_crops.R")
  testthat::skip_if_not(
    file.exists(p),
    "validation/ is excluded from built package"
  )
  lines <- readLines(p)
  testthat::expect_false(any(grepl("/home/usuario", lines, fixed = TRUE)))

  env <- .val_script_env("lpjml_faostat_crops.R")
  run <- tibble::tribble(
    ~area_code, ~cft,    ~harvest_gc, ~area_ha,
    203L,       "maize", 0,           0
  )
  fao <- tibble::tribble(
    ~area_code, ~cft,    ~fao_production_t, ~fao_area_ha,
    203L,       "maize", 0,                 0
  )
  implied <- suppressMessages(utils::capture.output(
    res <- env$report_implied_carbon(run, fao)
  ))
  testthat::expect_identical(res$verdict, "INVALID")

  utils::capture.output(yld <- env$report_yield(run, fao))
  testthat::expect_true(is.na(yld$lpjml_t_dm_ha))
  testthat::expect_true(is.na(yld$fao_t_fm_ha))
})

# ---- 8. lpjml_forcing_pins.R -----------------------------------------------

test_that("lpjml_forcing_pins count_problem handles NULL and NA counts", {
  env <- .val_script_env("lpjml_forcing_pins.R")

  p1 <- env$count_problem(list(below = 0), list(below = NULL), "below")
  testthat::expect_length(p1, 1L)
  testthat::expect_match(p1, "below")

  p2 <- env$count_problem(
    list(below = NA_real_),
    list(below = NA_real_),
    "below"
  )
  testthat::expect_length(p2, 1L)

  p3 <- env$count_problem(list(below = 0), list(below = NA_real_), "below")
  testthat::expect_length(p3, 1L)
})

# ---- 9. lpjml_globalflux.R -------------------------------------------------

test_that("lpjml_globalflux handles zero, negative, and NA pools/fluxes", {
  env <- .val_script_env("lpjml_globalflux.R")

  yrs <- seq.int(1861L, 1900L)
  dat <- tibble::tibble(
    Year = yrs,
    SoilC = rep(0, length(yrs)),
    LitC = c(rep(-100, 20L), rep(-200, 20L)),
    VegC = c(rep(10, 39L), NA_real_)
  )
  flux <- list(data = dat, units = c(SoilC = "PgC"), dir = ".")
  utils::capture.output(tbl <- env$report_equilibration(flux, "test"))

  testthat::expect_identical(
    tbl$verdict[tbl$pool == "SoilC"],
    "equilibrated"
  )
  testthat::expect_identical(tbl$verdict[tbl$pool == "LitC"], "DRIFTING")
  testthat::expect_identical(tbl$verdict[tbl$pool == "VegC"], "INVALID")

  bdat <- tibble::tibble(
    Year = 2000L,
    GPP = NA_real_,
    NPP = 50,
    firec = NA_real_,
    harvestc = 1,
    transp = 10,
    evap = 5,
    interc = 2
  )
  bflux <- list(
    data = bdat,
    units = c(GPP = "PgC", firec = "PgC", harvestc = "PgC", transp = "km3"),
    dir = "."
  )
  out <- utils::capture.output(
    env$report_benchmarks(bflux, c(2000L, 2010L))
  )
  testthat::expect_true(any(grepl("NA", out, fixed = TRUE)))
})

# ---- 10. lpjml_pins.R ------------------------------------------------------

test_that("lpjml_pins flags NaN mean, NULL baseline fields, all-NA bounds", {
  env <- .val_script_env("lpjml_pins.R")

  testthat::expect_length(
    env$magnitude_problem(list(mean = NaN), list(mean = 10)),
    1L
  )
  testthat::expect_length(
    env$magnitude_problem(list(mean = 10), list(mean = NULL)),
    1L
  )
  testthat::expect_length(
    env$magnitude_problem(list(mean = 1), list(mean = 0)),
    1L
  )
  testthat::expect_length(
    env$row_problem(list(n_rows = 10), list(n_rows = NULL)),
    1L
  )
  testthat::expect_length(
    env$span_problem(
      list(first_year = 1901, last_year = 2020),
      list(first_year = NULL, last_year = 2020)
    ),
    1L
  )

  all_na <- tibble::tibble(grass_npp = c(NA_real_, NA_real_))
  viol <- env$bound_violations(all_na, list(grass_npp = c(0, 5000)))
  inv_msg <- env$invariant_problem(list(violations = viol))
  testthat::expect_length(inv_msg, 1L)
  testthat::expect_match(inv_msg, "IMPOSSIBLE VALUES")
})

# ---- 11. lpjml_wind_provenance.R -------------------------------------------

test_that("lpjml_wind_provenance chunk discovery and zero annual diff", {
  env <- .val_script_env("lpjml_wind_provenance.R")

  tmp <- withr::local_tempdir()
  file.create(file.path(
    tmp,
    "gswp3-w5e5_obsclim_sfcwind_global_daily_1901_1910.nc"
  ))
  file.create(file.path(tmp, "sfcwind_monthly_1901_1910.nc"))
  file.create(file.path(tmp, "sfcwind_monthly_1901_1920.nc"))

  found <- env$discover_3a_chunks(tmp)
  testthat::expect_equal(nrow(found), 2L)
  testthat::expect_equal(found$kind, c("monthly", "monthly"))
  testthat::expect_setequal(found$last_year, c(1910L, 1920L))

  testthat::expect_error(env$.parse_cdo_num(character(), "cdo"))
  testthat::expect_error(env$.parse_cdo_num("not_a_num", "cdo"))
  testthat::expect_equal(env$.parse_cdo_num(" 0.125 ", "cdo"), 0.125)

  tab <- tibble::tibble(
    chunk = "1901-1910",
    steps = 120L,
    mean_abs_diff = 0,
    max_abs_diff = 0,
    annual_max_abs = 0,
    mean_bias = 0,
    note = NA_character_
  )
  testthat::expect_no_error(suppressMessages(
    utils::capture.output(env$report_release_difference(tab, tmp))
  ))
})

# ---- 12. nass_sum.R --------------------------------------------------------

test_that("nass_sum handles empty JSON array and missing crops.csv safely", {
  env <- .val_script_env("nass_sum.R")

  tmp <- withr::local_tempdir()
  cfg <- file.path(tmp, "local_paths.json")
  writeLines("{\"WHEP_NASS_DIR\": []}", cfg)

  withr::local_envvar(WHEP_NASS_DIR = "")
  testthat::expect_error(
    env$.resolve_nass_dir(cfg = cfg),
    "NASS dir not found"
  )

  slice <- file.path(tmp, "slice.csv")
  testthat::expect_error(
    env$.nass_prefilter(tmp, slice, env$.nass_crops())
  )
  testthat::expect_false(file.exists(slice))
  testthat::expect_error(env$.nass_parse_years("1990,bad"))
})

# ---- 13. n_balance_gridded.R -----------------------------------------------

test_that("n_balance_gridded fails on empty, NA, and missing-column inputs", {
  env <- .val_script_env("n_balance_gridded.R")

  empty_s <- tibble::tibble(
    n_input_std_t = numeric(),
    prod_n_t = numeric(),
    used_residue_n_t = numeric(),
    grazed_weeds_n_t = numeric(),
    surplus_n_t = numeric()
  )
  testthat::expect_false(env$.nbg_check_surplus(empty_s)$ok)

  na_s <- tibble::tribble(
    ~n_input_std_t, ~prod_n_t, ~used_residue_n_t, ~grazed_weeds_n_t, ~surplus_n_t,
    100,            40,        10,                5,                 45,
    100,            40,        10,                5,                 NA_real_
  )
  testthat::expect_false(env$.nbg_check_surplus(na_s)$ok)

  missing_col_s <- dplyr::select(na_s, -"grazed_weeds_n_t")
  testthat::expect_false(env$.nbg_check_surplus(missing_col_s)$ok)

  empty_b <- tibble::tibble(
    polity_code = character(),
    item_cbs_code = integer(),
    year = integer()
  )
  testthat::expect_false(env$.nbg_check_keys(empty_b)$ok)

  base <- list(measured = list(year = 2010, input_tg = 170))
  cmp <- env$.nbg_compare_baseline(
    list(year = NULL, input_tg = 170),
    base
  )
  testthat::expect_false(cmp$ok)
  testthat::expect_match(cmp$detail, "year")

  st <- new.env(parent = emptyenv())
  st$failures <- character()
  suppressMessages(env$.nbg_report(st, NA, "na check"))
  testthat::expect_identical(st$failures, "na check")
})

# ---- 14. n_balance_invariants.R --------------------------------------------

test_that("n_balance_invariants rejects empty, NA, tie, and dropped streams", {
  env <- .val_script_env("n_balance_invariants.R")

  empty_nb <- tibble::tibble(
    Year = integer(),
    Synthetic = numeric(),
    Excreta = numeric(),
    Solid = numeric(),
    Liquid = numeric(),
    Urban = numeric(),
    BNF = numeric(),
    Deposition = numeric(),
    N_input_std = numeric()
  )
  testthat::expect_false(env$.nbi_check_input_identity(empty_nb)$ok)
  testthat::expect_false(env$.nbi_check_excreta_nonzero(empty_nb)$ok)

  # NA in Solid must not drop Excreta in manure sum.
  nb_na <- tibble::tribble(
    ~Year, ~Excreta, ~Solid,   ~Liquid,
    2010L, 120,      NA_real_, 0
  )
  excr <- tibble::tribble(~Year, ~N_excr_MgN, 2010L, 100)
  c2 <- env$.nbi_check_manure_excretion(nb_na, excr)
  testthat::expect_false(c2$ok)

  # No overlapping years must fail, not pass vacuously or crash.
  c2_none <- env$.nbi_check_manure_excretion(
    nb_na,
    tibble::tribble(~Year, ~N_excr_MgN, 2011L, 100)
  )
  testthat::expect_false(c2_none$ok)
  testthat::expect_length(c2_none$detail, 1L)

  # Ties in worst ratio must still produce length-1 detail.
  nb_tie <- tibble::tribble(
    ~Year, ~Excreta, ~Solid, ~Liquid,
    2010L, 50,       0,      0,
    2011L, 50,       0,      0
  )
  ex_tie <- tibble::tribble(
    ~Year, ~N_excr_MgN,
    2010L, 100,
    2011L, 100
  )
  c2_tie <- env$.nbi_check_manure_excretion(nb_tie, ex_tie)
  testthat::expect_true(c2_tie$ok)
  testthat::expect_length(c2_tie$detail, 1L)
})

# ---- 15. n_deposition_emep.R -----------------------------------------------

test_that("n_deposition_emep uses half-open intervals and validates years", {
  env <- .val_script_env("n_deposition_emep.R")

  sup <- tibble::tribble(
    ~lon, ~lat, ~start_year, ~end_year, ~polity_area_ha, ~cell_area_ha,
    45.25, 24.25, 1924L,     2000L,     100,             100,
    45.25, 24.25, 2000L,     2025L,     100,             100
  )
  ls_tbl <- env$.vd_land_share_from(sup)
  testthat::expect_equal(ls_tbl$territory_share, 1)

  testthat::expect_error(env$.vd_parse_years(c("2019", "1990")))
  testthat::expect_error(env$.vd_parse_years(c("bad", "2019")))

  empty_core <- tibble::tibble(
    year = integer(),
    n_cells = integer(),
    hani_kgn_ha = numeric(),
    emep_kgn_ha = numeric(),
    ratio = numeric(),
    gap_tg = numeric()
  )
  empty_bc <- tibble::tibble(area_code = integer(), emep_core = logical())
  m <- env$.vd_format_metric(empty_core, empty_bc, 1990L, 2019L)
  testthat::expect_length(m, 1L)
  testthat::expect_match(m, "^METRIC ")
})

# ---- 16. nourishment_axis.R ------------------------------------------------

test_that("nourishment_axis uses polity_code and NA-safe weighted mean", {
  env <- .val_script_env("nourishment_axis.R")

  testthat::expect_equal(
    env$.na_weighted(c(10, 20), c(1, NA_real_)),
    10
  )
  testthat::expect_error(env$.na_parse_year("bad"))

  wide_cbs <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~food,
    2010L, "ESP-1800-2025", 2511L,          1000
  )
  cbs_food <- env$.na_prep_cbs_food(wide_cbs, 2010L)
  testthat::expect_true("polity_code" %in% names(cbs_food))
  testthat::expect_equal(nrow(cbs_food), 1L)

  supply <- tibble::tribble(
    ~year, ~polity_code,    ~energy_kcal_cap_day, ~protein_g_cap_day, ~population,
    2010L, "ESP-1800-2025", 3000,                 100,                46e6
  )
  fbs_raw <- tibble::tribble(
    ~Year, ~Element,                                   ~`Element Code`, ~`Item Code`, ~`Area Code`, ~Value,
    2010L, "Food supply (kcal/capita/day)",            664L,            2901L,        203L,         3000,
    2010L, "Protein supply quantity (g/capita/day)",   674L,            2901L,        203L,         100,
    2010L, "Protein supply quantity (t)",              671L,            2511L,        203L,         80
  )
  cmp <- env$.na_compare_grand_total(supply, fbs_raw, 2010L)
  testthat::expect_equal(nrow(cmp), 1L)
  testthat::expect_equal(cmp$ratio_energy, 1)

  pi_res <- env$.na_compare_per_item(cbs_food, fbs_raw, 2010L)
  testthat::expect_equal(nrow(pi_res$by_item), 1L)
})

# ---- 17. psd_production.R --------------------------------------------------

test_that("psd_production parses comma values and aborts on empty output", {
  env <- .val_script_env("psd_production.R")

  dt_comma <- data.table::data.table(
    Attribute_Description = "Production",
    Market_Year = 2000L,
    Commodity_Description = "Wheat",
    Country_Name = "United States",
    Value = "1,250"
  )
  gt <- env$.psd_extract_gt(dt_comma, years = 2000L)
  testthat::expect_equal(nrow(gt), 1L)
  testthat::expect_equal(gt$gt_value, 1250000)

  dt_none <- data.table::data.table(
    Attribute_Description = "Area",
    Market_Year = 2000L,
    Commodity_Description = "Wheat",
    Country_Name = "United States",
    Value = "100"
  )
  testthat::expect_error(env$.psd_extract_gt(dt_none, years = 2000L))
})

# ---- 18. residue_base_dm.R -------------------------------------------------

test_that("residue_base_dm handles empty/NA world gate and unit basis", {
  env <- .val_script_env("residue_base_dm.R")

  empty_res <- tibble::tibble(
    item_cbs_code_residue = integer(),
    value = numeric(),
    value_dm = numeric()
  )
  testthat::expect_error(
    suppressMessages(env$.rbd_check_unit_basis(empty_res)),
    class = "rlang_error"
  )

  empty_w <- tibble::tibble(year = integer(), outside = logical())
  testthat::expect_error(
    env$.rbd_check_world_gate(empty_w),
    class = "rlang_error"
  )

  na_w <- tibble::tribble(~year, ~outside, 2000L, FALSE, 2001L, NA)
  testthat::expect_error(
    env$.rbd_check_world_gate(na_w),
    class = "rlang_error"
  )

  na_palm <- tibble::tribble(~year, ~above_upper_bound, 2010L, NA)
  testthat::expect_no_error(env$.rbd_warn_palm_mys(na_palm))
})

# ---- 19. rice_mass_basis.R -------------------------------------------------

test_that("rice_mass_basis aborts cleanly on zero overlap and drops Inf", {
  env <- .val_script_env("rice_mass_basis.R")

  dt_new <- data.table::data.table(
    year = 2010L,
    area_code = 1L,
    item_cbs_code = 2807L,
    element = "food",
    value = Inf
  )
  dt_old <- data.table::data.table(
    year = 2010L,
    area_code = 1L,
    item_cbs_code = 2807L,
    element = "food",
    value = 10
  )
  ratio <- env$.vintage_ratio(dt_new, dt_old, 2807L)
  testthat::expect_equal(ratio$n, 0L)
  testthat::expect_error(
    env$.check_rice_ratio(ratio, tol = 0.05),
    class = "rlang_error"
  )
})

# ---- 20. soc_benchmark.R ---------------------------------------------------

test_that("soc_benchmark cache hash does not collide on shared prefixes", {
  env <- .val_script_env("soc_benchmark.R")

  h1 <- substr(
    env$.soc_key_hash("/home/usuario/runs/lpjml_597|2000-2010"),
    1,
    16
  )
  h2 <- substr(
    env$.soc_key_hash("/home/usuario/runs/lpjml_611|2000-2010"),
    1,
    16
  )
  testthat::expect_false(identical(h1, h2))
})

test_that("soc_benchmark invariants and baseline catch empty/dropped/NA", {
  env <- .val_script_env("soc_benchmark.R")

  empty_d <- tibble::tibble(
    lpjml_topsoil = numeric(),
    topsoil_share = numeric(),
    response_nv = numeric()
  )
  empty_c <- tibble::tibble(
    class = character(),
    lpjml_stock = numeric(),
    lpjml_equilibrium = numeric(),
    soilgrids = numeric(),
    gsocmap = numeric(),
    hwsd = numeric()
  )
  empty_b <- list(n = 0L, ratio_of_means = NaN, median_factor = NA_real_)
  fails <- env$soc_invariants(empty_d, empty_c, empty_b)
  testthat::expect_gt(length(fails), 0L)

  tmp_base <- withr::local_tempfile(fileext = ".json")
  base_obj <- list(
    classes = tibble::tribble(
      ~class,     ~lpjml_stock, ~lpjml_equilibrium, ~soilgrids, ~gsocmap,
      "natural",  80,           70,                 75,         72,
      "cropland", 40,           15,                 38,         36
    )
  )
  jsonlite::write_json(base_obj, tmp_base, auto_unbox = TRUE)
  env$SOC_BASELINE <- tmp_base

  cur_dropped <- list(
    classes = tibble::tribble(
      ~class,    ~lpjml_stock, ~lpjml_equilibrium, ~soilgrids, ~gsocmap,
      "natural", NA_real_,     70,                 75,         72
    )
  )
  utils::capture.output(moved <- env$soc_compare_baseline(cur_dropped))
  testthat::expect_gte(moved, 2L)
})

# ---- 21. spam_intensity.R --------------------------------------------------

test_that("spam_intensity rejects name_cntr, missing crops, and empty gt", {
  env <- .val_script_env("spam_intensity.R")

  tmp_name <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("name_cntr,whea_a", "United States,100"), tmp_name)
  testthat::expect_error(env$.spam_country_area(tmp_name))

  tmp_nocrop <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("iso3,other_a", "USA,100"), tmp_nocrop)
  testthat::expect_error(env$.spam_country_area(tmp_nocrop))

  p <- data.table::data.table(
    iso3 = "ZZZ",
    area = 10,
    item_cbs_code = 2511L,
    crop = "Wheat"
  )
  h <- data.table::data.table(
    iso3 = "ZZZ",
    area = 12,
    item_cbs_code = 2511L,
    crop = "Wheat"
  )
  iso <- data.table::data.table(iso3 = "USA", area_code = 231L)
  testthat::expect_error(env$.spam_build_gt(p, h, iso))
})

# ---- 22. spatialize_crop_pins.R --------------------------------------------

test_that("spatialize_crop_pins catches invalid config, empty, bad irrig", {
  env <- .val_script_env("spatialize_crop_pins.R")

  testthat::expect_error(env$.scp_parse_config("", "1e-6"))
  testthat::expect_error(env$.scp_parse_config("2010", ""))
  testthat::expect_error(env$.scp_parse_config("2010", "-1"))

  prod <- tibble::tribble(~year, ~item_prod_code, ~production_ha, 2010L, 15L, 100)
  ca <- tibble::tribble(
    ~year, ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
    2010L, 15L,             NA_real_,           50,
    2010L, 15L,             100,                -5
  )
  cp <- tibble::tribble(~item_prod_code, ~harvest_fraction, 15L, 0.5)
  mc <- tibble::tribble(~year, 2010L)

  res <- env$.scp_evaluate(prod, ca, cp, mc, rastered = 15L, 2010L, 1e-6)
  testthat::expect_equal(res$failures[["bad_irrigation"]], 2L)

  empty_res <- env$.scp_evaluate(
    prod[0, ],
    ca[0, ],
    cp,
    mc,
    rastered = 15L,
    2010L,
    1e-6
  )
  testthat::expect_true(any(empty_res$failures > 0L))
})

# ---- 23. spatialize_grid_vintage.R -----------------------------------------

test_that("spatialize_grid_vintage metric handles missing cropland and ties", {
  env <- .val_script_env("spatialize_grid_vintage.R")

  no_crop <- tibble::tribble(
    ~year, ~n_cells_absent,
    2000L, 5L,
    2010L, 2L
  )
  m1 <- env$.gv_format_metric(no_crop, 0L)
  testthat::expect_match(m1, "n_cells_absent_1851=NA")
  testthat::expect_match(m1, "cropland_loss_pct_max=NA")

  tied <- tibble::tribble(
    ~year, ~n_cells_absent, ~cropland_loss_pct,
    1851L, 10L,             5.0,
    1901L, 8L,              5.0
  )
  m2 <- env$.gv_format_metric(tied, 0L)
  testthat::expect_match(m2, "n_cells_absent_1851=10")
  testthat::expect_match(m2, "cropland_loss_pct_max=5.00")
  testthat::expect_match(m2, "at_year=1851")

  testthat::expect_false(env$.gv_can_run_engine(2010L, tibble::tibble(), NULL))
  testthat::expect_true(is.na(env$.gv_pct(0, 0)))
})

# ---- 24. temp_grassland_6633.R ---------------------------------------------

test_that("temp_grassland_6633 handles NA ratios, dropped concepts, empty", {
  env <- .val_script_env("temp_grassland_6633.R")

  baseline <- list(
    recorded_at = "2026-01-01",
    window = list(year_min = 2001L, year_max = 2023L),
    note = "test",
    cbs_3002 = list(n_pairs = 10L, sum_ratio = 0.5, median_ratio = 0.9),
    green_on_3002 = list(n_pairs = 10L, sum_ratio = 1.4, median_ratio = 1.4)
  )
  measured_na <- tibble::tribble(
    ~concept,   ~n_pairs, ~model_Mha, ~fao_Mha, ~sum_ratio, ~median_ratio,
    "cbs_3002", 10L,      1,          2,        0.5,        NA_real_
  )

  v <- env$.tg_judge_all(measured_na, baseline)
  testthat::expect_equal(nrow(v), 2L)
  testthat::expect_false(anyNA(v$fail))
  testthat::expect_true(all(v$fail))

  empty_prod <- tibble::tibble(
    year = integer(),
    area_code = integer(),
    item_cbs_code = integer(),
    value = numeric()
  )
  cov <- env$.tg_coverage(empty_prod)
  testthat::expect_true(is.na(cov$last_year))

  empty_pairs <- list(
    cbs_3002 = tibble::tibble(cls = character(), fao_ha = numeric())
  )
  m <- env$.tg_format_metric(
    2001L,
    2023L,
    cov,
    measured_na[0, ],
    empty_pairs,
    2L,
    1
  )
  testthat::expect_length(m, 1L)
  testthat::expect_match(m, "^METRIC ")
  testthat::expect_error(env$.tg_parse_perturb("bad"))
})

# ---- 25. upstream_coefs.R --------------------------------------------------

test_that("upstream_coefs handles new diff cols, vanished cols, Inf, double", {
  env <- .val_script_env("upstream_coefs.R")

  obs <- list(changed = c(ColA = 5L, ColB = 2L))
  exp_rec <- list(changed = list(ColA = 5L))
  cp <- env$column_problem(obs, exp_rec)
  testthat::expect_length(cp, 1L)
  testthat::expect_match(cp, "ColB \\(2 cells\\)")

  sp <- env$schema_problem(
    list(only_upstream = character(), only_packaged = character()),
    list(only_upstream = list("Old_Col"), only_packaged = list("Pkg_Col"))
  )
  testthat::expect_length(sp, 2L)

  testthat::expect_identical(env$cell_differences(c(Inf, 1), c(Inf, 1)), 0L)
  testthat::expect_identical(env$cell_differences(c(Inf, 1), c(-Inf, 1)), 1L)

  rp <- env$row_problem(list(
    upstream_rows = 421,
    packaged_rows = 421,
    expected_rows = 421
  ))
  testthat::expect_length(rp, 0L)
})
