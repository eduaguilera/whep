# Direct offline unit tests for `R/cbs_history.R` covering historical CBS
# ingestion, polity resolution adapters, supply reconstruction and negative-
# supply provenance, seed/share interpolation and overflow edges, proxy key
# helpers and legacy/SSM backcast internals, uncertainty bounds, and 0-row/NA
# edge cases. Complementary to `test_cbs_history_overflow.R`,
# `test_cbs_history_polity.R`, and `test_cbs_history_ssm.R`.

.ch_empty_pa <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs = character(),
    item_cbs_code = integer(),
    area_ha = double()
  )
}

.ch_empty_pop <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    pop = double()
  )
}

.ch_empty_land <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    Cropland = double(),
    Pasture = double(),
    agriland = double()
  )
}

.ch_std_inputs <- function(yrs = 1950L:1965L) {
  pols <- c("ESP-1800-2025", "FRA-1919-2025")
  n <- length(yrs)
  list(
    primary_cbs_area = tibble::tibble(
      year = rep(yrs, times = 2L),
      polity_code = rep(pols, each = n),
      item_cbs = "Wheat and products",
      item_cbs_code = 2511L,
      area_ha = c(
        seq(100, by = 10, length.out = n),
        seq(200, by = 20, length.out = n)
      )
    ),
    gdp_pop = tibble::tibble(
      year = rep(yrs, times = 2L),
      polity_code = rep(pols, each = n),
      pop = c(
        seq(1000, by = 50, length.out = n),
        seq(2000, by = 100, length.out = n)
      ),
      GDPpc = c(
        seq(1500, by = 60, length.out = n),
        seq(2500, by = 80, length.out = n)
      )
    ),
    land_areas_wide = tibble::tibble(
      year = rep(yrs, times = 2L),
      polity_code = rep(pols, each = n),
      Cropland = rep(seq(50, by = 2, length.out = n), times = 2L),
      Pasture = rep(seq(50, by = 1, length.out = n), times = 2L),
      agriland = rep(seq(100, by = 3, length.out = n), times = 2L)
    )
  )
}

# -- Historical CBS ingestion (.prepare_historical_cbs) -----------------------

test_that(".prepare_historical_cbs handles NULL, 0-row, and invalid inputs", {
  e_def <- whep:::.prepare_historical_cbs(NULL, years = 1950L:1960L)
  expect_equal(nrow(e_def), 0L)
  expect_named(e_def, whep:::.historical_cbs_cols(include_legacy = FALSE))
  expect_identical(e_def, whep:::.empty_historical_cbs(include_legacy = FALSE))

  e_leg <- whep:::.empty_historical_cbs(include_legacy = TRUE)
  expect_equal(nrow(e_leg), 0L)
  expect_named(e_leg, whep:::.historical_cbs_cols(include_legacy = TRUE))
  expect_equal(which(names(e_leg) == "area_code"), 4L)

  zero_df <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    value = double()
  )
  expect_equal(
    nrow(whep:::.prepare_historical_cbs(zero_df, years = 1950L)),
    0L
  )

  # Missing required columns abort cleanly.
  expect_error(
    whep:::.prepare_historical_cbs(
      tibble::tibble(polity_code = "ESP-1800-2025", item_cbs_code = 2511L),
      years = 1950L
    ),
    "Missing"
  )
  expect_error(
    whep:::.prepare_historical_cbs(
      tibble::tibble(year = 1950L, polity_code = "ESP-1800-2025", value = 10),
      years = 1950L
    ),
    "missing required CBS columns"
  )
  expect_error(
    whep:::.prepare_historical_cbs(123L, years = 1950L),
    "historical_data"
  )
  expect_error(
    whep:::.prepare_historical_cbs(
      file.path(tempdir(), "does_not_exist_whep.csv"),
      years = 1950L
    ),
    "does not exist"
  )
  bad_ext <- withr::local_tempfile(fileext = ".txt")
  writeLines("a,b", bad_ext)
  expect_error(
    whep:::.prepare_historical_cbs(bad_ext, years = 1950L),
    "parquet.*csv"
  )
})

test_that(".normalise_historical_unit and .prepare_historical_cbs scale units and harmonise elements", {
  norm_u <- whep:::.normalise_historical_unit(
    c("  TONS  ", "Ton", "1000 tonnes", "t", "ha", NA_character_)
  )
  expect_equal(norm_u, c("tonnes", "tonnes", "1000 tonnes", "t", "ha", NA))

  raw_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,                    ~unit,          ~value, ~source,
    1950L, "ESP-1800-2025", 2511L,          NA_character_,               "1000 tonnes",  2.5,    "mitchell",
    1950L, "ESP-1800-2025", 2513L,          "Production",                "1000 t",       1.2,    "historical_src",
    1950L, "ESP-1800-2025", 2511L,          "Import Quantity",           "tons",         40,     "",
    1950L, "ESP-1800-2025", 2511L,          "Export Quantity",           "ton",          15,     NA_character_,
    1950L, "ESP-1800-2025", 2511L,          "Food",                      "t",            300,    "custom",
    1950L, "ESP-1800-2025", 2511L,          "Stock Variation",           "tonne",        -10,    "custom",
    1950L, "ESP-1800-2025", 2511L,          "Domestic supply quantity",  "",             500,    "custom",
    1950L, "ESP-1800-2025", 2511L,          "Feed",                      NA_character_,  60,     "custom",
    1950L, "ESP-1800-2025", 2511L,          "Area harvested",            "ha",           99,     "custom",
    1950L, "ESP-1800-2025", 2511L,          "Processed",                 "tonnes",       88,     "custom",
    1950L, "ESP-1800-2025", 2511L,          "seed",                      "tonnes",       Inf,    "custom",
    1950L, "ESP-1800-2025", 2511L,          "other_uses",                "tonnes",       NaN,    "custom",
    1955L, "ESP-1800-2025", 2511L,          "production",                "tonnes",       999,    "custom"
  )

  res <- suppressMessages(
    whep:::.prepare_historical_cbs(raw_tbl, years = 1950L)
  )

  expect_false("area_code" %in% names(res))
  expect_equal(nrow(res), 8L)
  # Default blank element with 1000 tonnes -> production * 1000.
  w_prod <- dplyr::filter(
    res,
    .data$item_cbs_code == 2511L,
    .data$element == "production"
  )
  expect_equal(w_prod$value, 2500)
  expect_equal(w_prod$source, "historical_mitchell")
  expect_equal(w_prod$area, "Spain")

  # Already-prefixed source is not double-prefixed.
  b_prod <- dplyr::filter(res, .data$item_cbs_code == 2513L)
  expect_equal(b_prod$value, 1200)
  expect_equal(b_prod$source, "historical_src")

  # Blank / NA sources become "historical_unknown".
  w_imp <- dplyr::filter(res, .data$element == "import")
  w_exp <- dplyr::filter(res, .data$element == "export")
  expect_equal(w_imp$value, 40)
  expect_equal(w_imp$source, "historical_unknown")
  expect_equal(w_exp$value, 15)
  expect_equal(w_exp$source, "historical_unknown")

  # Non-CBS elements ("Area harvested", "Processed"), Inf, NaN, out-of-window dropped.
  expect_setequal(
    res$element,
    c(
      "production",
      "import",
      "export",
      "food",
      "stock_variation",
      "domestic_supply",
      "feed"
    )
  )
})

test_that(".prepare_historical_cbs reads csv/parquet files, collapses duplicates, handles legacy polity_area_code, and carries restricted access", {
  # Offline CSV and Parquet path ingestion.
  file_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,         ~value, ~source,
    1950L, "ESP-1800-2025", "15",            "tonnes",      100,    "src_b",
    1950L, "ESP-1800-2025", "15",            "tonnes",      200,    "src_a",
    1950L, "ESP-1800-2025", "27",            "1000 tonnes", 1,      "FAOSTAT_prod"
  )
  csv_p <- withr::local_tempfile(fileext = ".csv")
  pq_p <- withr::local_tempfile(fileext = ".parquet")
  readr::write_csv(file_tbl, csv_p)
  nanoparquet::write_parquet(file_tbl, pq_p)

  res_csv <- suppressMessages(
    whep:::.prepare_historical_cbs(csv_p, years = 1950L)
  )
  res_pq <- suppressMessages(
    whep:::.prepare_historical_cbs(pq_p, years = 1950L)
  )
  expect_equal(res_csv, res_pq)

  # Duplicates collapse via arithmetic mean and alphabetical tiebreak on source.
  w_row <- dplyr::filter(res_csv, .data$item_cbs_code == 2511L)
  expect_equal(w_row$value, 150)
  expect_equal(w_row$source, "historical_src_a")

  # Paddy rice (27) converts to milled equivalent (0.67 * 1000 = 670).
  r_row <- dplyr::filter(res_csv, .data$item_cbs_code == 2807L)
  expect_equal(r_row$value, 670, tolerance = 1e-10)

  # Legacy `polity_area_code` + partial `polity_code` resolution + unmapped drop
  # + restricted access carry on non-empty prepared output.
  leg_tbl <- whep:::.mark_restricted_derived(tibble::tribble(
    ~year, ~polity_area_code, ~polity_code,    ~item_cbs_code, ~element,     ~value, ~source,
    1950L, 203L,              NA_character_,   2511L,          "production", 100,    "src_a",
    1950L, 68L,               "FRA-1919-2025", 2511L,          "production", 200,    "src_a",
    1950L, 252L,              NA_character_,   2511L,          "production", 300,    "src_a"
  ))
  res_leg <- suppressMessages(
    whep:::.prepare_historical_cbs(leg_tbl, years = 1950L)
  )
  expect_true("area_code" %in% names(res_leg))
  expect_setequal(res_leg$polity_code, c("ESP-1800-2025", "FRA-1919-2025"))
  expect_equal(
    res_leg$area_code[res_leg$polity_code == "ESP-1800-2025"],
    203L
  )
  expect_identical(whep::whep_data_access(res_leg), "restricted")

  # All unmapped legacy rows return typed empty frame WITH `area_code`.
  unm_tbl <- tibble::tibble(
    year = 1950L,
    area_code = 252L,
    item_cbs_code = 2511L,
    element = "production",
    value = 50,
    source = "src_a"
  )
  res_unm <- suppressMessages(
    whep:::.prepare_historical_cbs(unm_tbl, years = 1950L)
  )
  expect_equal(nrow(res_unm), 0L)
  expect_true("area_code" %in% names(res_unm))
})

# -- Polity adapters, display labels & collapse -------------------------------

test_that(".resolve_area_year_polity handles empty, NA, duplicates, and year-aware transitions", {
  expect_identical(
    whep:::.resolve_area_year_polity(integer(), integer()),
    character()
  )
  expect_true(all(is.na(
    whep:::.resolve_area_year_polity(
      c(NA_integer_, 203L),
      c(1950L, NA_integer_)
    )
  )))

  # Duplicates preserve exact length and order; post-1961 reflects splits.
  codes <- c(203L, 203L, 206L, 276L, 252L)
  yrs <- c(1950L, 1950L, 2010L, 2015L, 1950L)
  res <- whep:::.resolve_area_year_polity(codes, yrs)
  expect_length(res, 5L)
  expect_equal(res[1L], "ESP-1800-2025")
  expect_equal(res[2L], "ESP-1800-2025")
  expect_equal(res[3L], "SUD-1956-2011")
  expect_equal(res[4L], "SDN-2011-2025")
  expect_true(is.na(res[5L]))
})

test_that(".ensure_cbs_hist_polity and .enter/.exit_cbs_hist_polity cover all key modes", {
  # Factor polity_code coerced; partial NA/blank backfilled from area_code;
  # caller data.table is never mutated.
  dt_in <- data.table::data.table(
    year = c(1950L, 1950L, 1950L),
    area_code = c(203L, 68L, 231L),
    polity_code = factor(c("ESP-1800-2025", NA, "   "))
  )
  snap <- serialize(dt_in, NULL)
  ens <- whep:::.ensure_cbs_hist_polity(dt_in, drop_legacy = TRUE)
  expect_identical(serialize(dt_in, NULL), snap)
  expect_type(ens$polity_code, "character")
  expect_false("area_code" %in% names(ens))
  expect_equal(
    ens$polity_code,
    c("ESP-1800-2025", "FRA-1919-2025", "USA-1959-2025")
  )

  # All-NA polity_code falls through to reporting_polity_code.
  rep_tbl <- tibble::tibble(
    year = 1950L,
    polity_code = NA_character_,
    reporting_polity_code = "ESP-1800-2025"
  )
  ens_rep <- whep:::.ensure_cbs_hist_polity(rep_tbl)
  expect_equal(ens_rep$polity_code, "ESP-1800-2025")

  # Missing all geo columns yields NA_character_ (non-empty and 0-row).
  no_geo <- tibble::tibble(year = 1950L, value = 1)
  expect_true(is.na(whep:::.ensure_cbs_hist_polity(no_geo)$polity_code))
  no_geo0 <- whep:::.ensure_cbs_hist_polity(no_geo[0L, ])
  expect_equal(nrow(no_geo0), 0L)
  expect_type(no_geo0$polity_code, "character")

  # Enter/exit round-trip for native polity, legacy-only, and dual-key callers.
  nat <- tibble::tibble(year = 1950L, polity_code = "ESP-1800-2025", v = 1)
  ctx_nat <- whep:::.enter_cbs_hist_polity(nat)
  expect_false(ctx_nat$has_legacy)
  expect_identical(whep:::.exit_cbs_hist_polity(nat, ctx_nat), nat)

  leg <- tibble::tibble(year = 1950L, area_code = 203L, area = "Spain", v = 1)
  ctx_leg <- whep:::.enter_cbs_hist_polity(leg, drop_legacy = TRUE)
  expect_true(ctx_leg$has_legacy)
  expect_false(ctx_leg$had_polity)
  expect_false("area_code" %in% names(ctx_leg$dt))
  out_leg <- whep:::.exit_cbs_hist_polity(
    tibble::as_tibble(ctx_leg$dt),
    ctx_leg,
    reorder = TRUE
  )
  expect_false("polity_code" %in% names(out_leg))
  expect_equal(out_leg$area_code, 203L)
  expect_equal(names(out_leg)[seq_len(3L)], c("year", "area", "area_code"))

  dual <- tibble::tibble(
    year = 1950L,
    polity_code = "ESP-1800-2025",
    area_code = 203L,
    area = "Spain",
    v = 1
  )
  ctx_dual <- whep:::.enter_cbs_hist_polity(dual, drop_legacy = TRUE)
  out_dual <- whep:::.exit_cbs_hist_polity(
    tibble::as_tibble(ctx_dual$dt),
    ctx_dual,
    reorder = TRUE
  )
  expect_equal(
    names(out_dual)[seq_len(4L)],
    c("year", "area", "polity_code", "area_code")
  )
  expect_equal(out_dual$area_code, 203L)
})

test_that(".hist_worst_geo, .polity_display_name, .cbs_polity_labels, and .collapse_cbs_hist_polity work on edge cases", {
  expect_equal(
    whep:::.hist_worst_geo(tibble::tibble(polity_code = "ESP-1800-2025")),
    "ESP-1800-2025"
  )
  expect_equal(
    whep:::.hist_worst_geo(tibble::tibble(area_code = 203L)),
    "area 203"
  )

  # Known polity resolves to display name; unknown falls back to code string.
  disp <- whep:::.polity_display_name(c("ESP-1800-2025", "ZZZ-9999-9999"))
  expect_equal(disp, c("Spain", "ZZZ-9999-9999"))

  # .cbs_polity_labels: 0-row, source priority, and missing source column.
  e_lbl <- whep:::.cbs_polity_labels(data.table::data.table(
    polity_code = character(),
    year = integer(),
    area = character(),
    source = character()
  ))
  expect_equal(nrow(e_lbl), 0L)
  expect_named(e_lbl, c("polity_code", "area"))

  lbl_dt <- data.table::data.table(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025", "FRA-1919-2025"),
    year = c(1950L, 1961L, 1950L),
    area = c("Old Spain", "Spain", "France"),
    source = c("historical_custom", "FAOSTAT_FBS_Old", "unknown_src")
  )
  lbl_out <- whep:::.cbs_polity_labels(lbl_dt)
  expect_equal(lbl_out$area[lbl_out$polity_code == "ESP-1800-2025"], "Spain")
  expect_equal(lbl_out$area[lbl_out$polity_code == "FRA-1919-2025"], "France")

  lbl_nosrc <- whep:::.cbs_polity_labels(lbl_dt[, .(polity_code, year, area)])
  expect_equal(nrow(lbl_nosrc), 2L)

  # .attach_cbs_polity_label replaces existing area and sets lead order.
  base_dt <- data.table::data.table(
    value = 10,
    area = "Wrong",
    polity_code = "ESP-1800-2025",
    year = 1950L
  )
  snap_b <- serialize(base_dt, NULL)
  att <- whep:::.attach_cbs_polity_label(base_dt, lbl_out)
  expect_identical(serialize(base_dt, NULL), snap_b)
  expect_equal(att$area, "Spain")
  expect_equal(names(att)[seq_len(3L)], c("year", "polity_code", "area"))

  # .collapse_cbs_hist_polity: flag folding, source ranking, missing source,
  # DT immutability, and restricted access carry.
  col_dt <- data.table::data.table(
    year = c(1961L, 1961L, 1961L, 1961L, 1961L),
    polity_code = rep("ESP-1800-2025", 5L),
    area = rep("Spain", 5L),
    item_cbs = rep("Wheat and products", 5L),
    item_cbs_code = rep(2511L, 5L),
    element = c("food", "food", "food", "feed", "feed"),
    value = c(100, 120, 999, 50, 70),
    source = c(
      "FAOSTAT_FBS_Old",
      "FAOSTAT_FBS_Old",
      "FAOSTAT_CBS",
      "FAOSTAT_FBS_Old",
      "FAOSTAT_FBS_Old"
    ),
    fao_flag = c("A", "A", "E", "A", "E")
  )
  col_dt <- whep:::.mark_restricted_derived(col_dt)
  snap_c <- serialize(col_dt, NULL)
  collapsed <- whep:::.collapse_cbs_hist_polity(col_dt)
  expect_identical(serialize(col_dt, NULL), snap_c)
  expect_identical(whep::whep_data_access(collapsed), "restricted")

  food_r <- dplyr::filter(collapsed, .data$element == "food")
  feed_r <- dplyr::filter(collapsed, .data$element == "feed")
  expect_equal(food_r$value, 110)
  expect_equal(food_r$source, "FAOSTAT_FBS_Old")
  expect_equal(food_r$fao_flag, "A")
  expect_equal(feed_r$value, 60)
  expect_true(is.na(feed_r$fao_flag))

  # Works with all-NA fao_flag and without source/area columns.
  min_dt <- data.table::data.table(
    year = c(1950L, 1950L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_cbs = c("Wheat and products", "Wheat and products"),
    item_cbs_code = c(2511L, 2511L),
    element = c("food", "food"),
    value = c(10, 30),
    fao_flag = c(NA_character_, NA_character_)
  )
  min_res <- whep:::.collapse_cbs_hist_polity(min_dt)
  expect_equal(min_res$value, 20)
  expect_true(is.na(min_res$source))
  expect_true(is.na(min_res$fao_flag))
})

# -- Supply reconstruction & negative supply policies -------------------------

test_that(".resolve_historical_supply handles positive, observed, NA, and negative policies", {
  expect_equal(
    whep:::.cbs_negative_supply_choices(),
    c("floor", "report", "abort")
  )

  wide_dt <- data.table::data.table(
    year = c(1950L, 1951L, 1952L, 1953L),
    polity_code = rep("ESP-1800-2025", 4L),
    item_cbs = rep("Wheat and products", 4L),
    item_cbs_code = rep(2511L, 4L),
    domestic_supply = c(NA_real_, 50, NA_real_, NA_real_),
    production = c(100, 10, 100, 100),
    import = c(20, 0, NA_real_, 10),
    export = c(30, 200, 10, 250)
  )
  snap <- serialize(wide_dt, NULL)

  # "floor": row 1 -> 90, row 2 keeps observed 50, row 3 -> NA, row 4 -> 0 (flagged).
  expect_warning(
    r_flr <- whep:::.resolve_historical_supply(wide_dt, "floor"),
    class = "whep_negative_supply"
  )
  expect_identical(serialize(wide_dt, NULL), snap)
  expect_equal(r_flr$domestic_supply, c(90, 50, NA_real_, 0))
  expect_equal(r_flr$supply_negative, c(FALSE, FALSE, FALSE, TRUE))

  # "report": row 4 keeps -140 and warns.
  expect_warning(
    r_rep <- whep:::.resolve_historical_supply(wide_dt, "report"),
    class = "whep_negative_supply"
  )
  expect_equal(r_rep$domestic_supply, c(90, 50, NA_real_, -140))
  expect_equal(r_rep$supply_negative, c(FALSE, FALSE, FALSE, TRUE))

  # "abort": refuses negative computed supply.
  expect_error(
    whep:::.resolve_historical_supply(wide_dt, "abort"),
    class = "whep_negative_supply"
  )

  # Clean frame (no negative computed supply) emits no warning even under "abort".
  clean_dt <- wide_dt[seq_len(3L)]
  r_clean <- expect_no_warning(
    whep:::.resolve_historical_supply(clean_dt, "abort")
  )
  expect_equal(r_clean$domestic_supply, c(90, 50, NA_real_))
  expect_equal(r_clean$supply_negative, c(FALSE, FALSE, FALSE))

  # .historical_fill_source() and .negative_supply_source() provenance labels.
  expect_equal(
    whep:::.historical_fill_source(c(TRUE, FALSE, NA), "floor"),
    c("historical_fill_floored_supply", "historical_fill", "historical_fill")
  )
  expect_equal(
    whep:::.historical_fill_source(c(TRUE, FALSE, NA), "report"),
    c("historical_fill_negative_supply", "historical_fill", "historical_fill")
  )
  expect_equal(
    whep:::.historical_fill_source(c(FALSE, FALSE), "abort"),
    "historical_fill"
  )
  expect_error(
    whep:::.historical_fill_source(FALSE, "invalid"),
    class = "rlang_error"
  )

  # Singular vs plural effect text and silent 0-row report.
  expect_match(
    whep:::.negative_supply_effect(1L, "floor"),
    "this row cannot source"
  )
  expect_match(
    whep:::.negative_supply_effect(3L, "report"),
    "these rows"
  )
  empty_neg <- whep:::.negative_computed_supply(
    clean_dt,
    c(90, -190, NA_real_)
  )
  expect_equal(nrow(empty_neg), 0L)
  expect_no_warning(whep:::.report_negative_supply(empty_neg, "floor"))
})

test_that(".cbs_extend_historical stamps floored vs negative supply fill provenance", {
  cbs_neg <- tibble::tribble(
    ~year, ~polity_code,    ~area,   ~item_cbs, ~item_cbs_code, ~element,          ~value, ~source,
    1950L, "USA-1959-2025", "USA",   "Tobacco", 2671L,          "production",      100,    "historical_test",
    1950L, "USA-1959-2025", "USA",   "Tobacco", 2671L,          "import",          0,      "historical_test",
    1950L, "USA-1959-2025", "USA",   "Tobacco", 2671L,          "export",          300,    "historical_test",
    1961L, "USA-1959-2025", "USA",   "Tobacco", 2671L,          "domestic_supply", 100,    "FAOSTAT_CBS",
    1961L, "USA-1959-2025", "USA",   "Tobacco", 2671L,          "other_uses",      80,     "FAOSTAT_CBS"
  )
  inputs_u <- list(
    primary_cbs_area = .ch_empty_pa(),
    gdp_pop = .ch_empty_pop(),
    land_areas_wide = .ch_empty_land()
  )

  res_flr <- suppressWarnings(suppressMessages(
    whep:::.cbs_extend_historical(
      cbs_neg,
      inputs_u,
      c(1950L, 1961L),
      negative_supply = "floor"
    )
  ))
  ou_flr <- dplyr::filter(
    res_flr,
    .data$year == 1950L,
    .data$element == "other_uses"
  )
  pr_flr <- dplyr::filter(
    res_flr,
    .data$year == 1950L,
    .data$element == "production"
  )
  expect_equal(ou_flr$value, 0)
  expect_equal(ou_flr$source, "historical_fill_floored_supply")
  expect_equal(pr_flr$source, "historical_test")

  res_rep <- suppressWarnings(suppressMessages(
    whep:::.cbs_extend_historical(
      cbs_neg,
      inputs_u,
      c(1950L, 1961L),
      negative_supply = "report"
    )
  ))
  ou_rep <- dplyr::filter(
    res_rep,
    .data$year == 1950L,
    .data$element == "other_uses"
  )
  expect_equal(ou_rep$value, -160)
  expect_equal(ou_rep$source, "historical_fill_negative_supply")
})

# -- Safe ratios, seed backcast messages & overflow helpers -------------------

test_that(".cbs_safe_ratio, .derive_seed_rate, and .report_seed_backcast cover all branches", {
  expect_equal(
    whep:::.cbs_safe_ratio(c(10, 5, NA, 0, -4), c(2, 0, 2, 0, 2)),
    c(5, NA_real_, NA_real_, NA_real_, -2)
  )
  expect_identical(
    whep:::.cbs_safe_ratio(numeric(), numeric()),
    numeric()
  )

  seed_dt <- data.table::data.table(
    seed = c(10, NA_real_, NA_real_, NA_real_),
    area_ha = c(50, 100, NA_real_, NA_real_),
    production = c(200, 400, 300, NA_real_)
  )
  snap <- serialize(seed_dt, NULL)
  sr_area <- whep:::.derive_seed_rate(seed_dt, "area_rate")
  sr_prod <- whep:::.derive_seed_rate(seed_dt, "production_share")
  expect_identical(serialize(seed_dt, NULL), snap)
  expect_equal(sr_area$seed_rate[1L], 0.2)
  expect_equal(sr_prod$seed_rate[1L], 0.05)

  # Report messages: 0 blocked, 1 blocked (singular), 2 blocked (plural).
  df_0blk <- tibble::tibble(
    seed = c(10, NA_real_),
    seed_rate = c(0.2, 0.2),
    area_ha = c(50, 80),
    production = c(200, 300)
  )
  m0 <- testthat::capture_messages(
    whep:::.report_seed_backcast(df_0blk, "area_rate")
  )
  expect_true(any(grepl("area_ha", m0, fixed = TRUE)))
  expect_false(any(grepl("booked as zero", m0, fixed = TRUE)))

  df_1blk <- tibble::tibble(
    seed = c(10, NA_real_),
    seed_rate = c(0.2, 0.2),
    area_ha = c(50, NA_real_),
    production = c(200, 300)
  )
  m1 <- testthat::capture_messages(
    whep:::.report_seed_backcast(df_1blk, "area_rate")
  )
  expect_true(any(grepl("has no", m1, fixed = TRUE)))

  df_2blk <- tibble::tibble(
    seed = c(10, NA_real_, NA_real_),
    seed_rate = c(0.05, 0.05, 0.05),
    area_ha = c(50, 60, 70),
    production = c(200, NA_real_, NA_real_)
  )
  m2 <- testthat::capture_messages(
    whep:::.report_seed_backcast(df_2blk, "production_share")
  )
  expect_true(any(grepl("production", m2, fixed = TRUE)))
  expect_true(any(grepl("have no", m2, fixed = TRUE)))
})

test_that("non-structural processing_primary overflow and .patch_dropped_overflow behave properly", {
  # Wheat is NOT in `.cbs_pp_items()`, so `processing_primary_share > 1` IS a
  # non-structural overflow and MUST be clamped/dropped/aborted.
  dt_over <- data.table::data.table(
    year = c(1950L, 1951L),
    polity_code = rep("ESP-1800-2025", 2L),
    item_cbs = c("Wheat and products", "Hops"),
    item_cbs_code = c(2511L, 677L),
    domestic_supply = c(100, 100),
    food = c(150, 50),
    feed = c(NA_real_, NA_real_),
    other_uses = c(NA_real_, NA_real_),
    processing = c(NA_real_, NA_real_),
    processing_primary = c(200, 250),
    food_share = c(1.5, 0.5),
    feed_share = c(NA_real_, NA_real_),
    other_uses_share = c(NA_real_, NA_real_),
    processing_share = c(NA_real_, NA_real_),
    processing_primary_share = c(2.0, 2.5)
  )
  over <- whep:::.destiny_shares_above_one(dt_over)
  expect_equal(nrow(over), 3L)
  expect_equal(
    over$structural[
      over$item_cbs == "Wheat and products" &
        over$destiny == "processing_primary"
    ],
    FALSE
  )
  expect_equal(
    over$structural[
      over$item_cbs == "Hops" & over$destiny == "processing_primary"
    ],
    TRUE
  )

  snap <- serialize(dt_over, NULL)
  expect_warning(
    r_clm <- whep:::.apply_share_overflow(dt_over, "clamp", over = over),
    class = "whep_destiny_share_overflow"
  )
  expect_identical(serialize(dt_over, NULL), snap)
  expect_equal(r_clm$food_share, c(1.0, 0.5))
  expect_equal(r_clm$processing_primary_share, c(1.0, 2.5))

  expect_warning(
    r_drp <- whep:::.apply_share_overflow(dt_over, "drop", over = over),
    class = "whep_destiny_share_overflow"
  )
  expect_true(is.na(r_drp$food_share[1L]))
  expect_true(is.na(r_drp$processing_primary_share[1L]))
  expect_equal(r_drp$processing_primary_share[2L], 2.5)

  expect_error(
    whep:::.apply_share_overflow(dt_over, "abort", over = over),
    class = "whep_destiny_share_overflow"
  )

  # .dropped_overflow_anchors excludes structural and processing_primary.
  dropped <- whep:::.dropped_overflow_anchors(over)
  expect_equal(nrow(dropped), 1L)
  expect_equal(dropped$destiny, "food")

  # .patch_dropped_overflow masks, restores, clears sd_log, and keeps DT immutable.
  dt_p <- data.table::copy(dt_over)
  dt_p[, food_sd_log := c(0.4, 0.2)]
  snap_p <- serialize(dt_p, NULL)
  masked <- whep:::.patch_dropped_overflow(dt_p, dropped, restore = FALSE)
  expect_identical(serialize(dt_p, NULL), snap_p)
  expect_true(is.na(masked$food[1L]))
  expect_equal(masked$food[2L], 50)

  restored <- whep:::.patch_dropped_overflow(masked, dropped, restore = TRUE)
  expect_equal(restored$food[1L], 150)
  expect_true(is.na(restored$food_sd_log[1L]))
  expect_equal(restored$food_sd_log[2L], 0.2)

  # NULL / 0-row dropped and 0-row df are clean no-ops.
  expect_identical(whep:::.patch_dropped_overflow(dt_p, NULL), dt_p)
  expect_identical(whep:::.patch_dropped_overflow(dt_p[0L], dropped), dt_p[0L])
  expect_null(whep:::.dropped_overflow_anchors(over[0L, ]))
})

# -- Linear share interpolation & application ---------------------------------

test_that(".fill_linear_grouped_vec and .fill_share_columns interpolate without group leakage", {
  # Group 1: leading NA (NOCB), non-uniform gap (1950->1954), trailing NA (LOCF).
  # Group 2: all-NA stays NA (no leakage from group 1).
  # Group 3: duplicate timestamp (denom == 0) does not produce NaN/Inf.
  tm <- c(1949, 1950, 1951, 1953, 1954, 1956, 1950, 1951, 1950, 1950, 1950)
  grp <- c(1L, 1L, 1L, 1L, 1L, 1L, 2L, 2L, 3L, 3L, 3L)
  val <- c(NA, 0.2, NA, NA, 0.6, NA, NA, NA, 0.3, NA, 0.7)

  res <- whep:::.fill_linear_grouped_vec(val, tm, grp)
  expect_equal(
    res[seq_len(6L)],
    c(0.2, 0.2, 0.3, 0.5, 0.6, 0.6),
    tolerance = 1e-12
  )
  expect_true(all(is.na(res[7L:8L])))
  expect_equal(res[c(9L, 11L)], c(0.3, 0.7))
  expect_true(is.na(res[10L]))
  expect_false(any(is.nan(res) | is.infinite(res)))

  # No-NA vector returns unchanged.
  expect_identical(
    whep:::.fill_linear_grouped_vec(c(1, 2), c(1950, 1951), c(1L, 1L)),
    c(1, 2)
  )

  # .fill_share_columns handles unsorted input, missing optional share cols, 0 rows.
  sh_dt <- data.table::data.table(
    polity_code = rep("ESP-1800-2025", 3L),
    item_cbs = rep("Wheat and products", 3L),
    item_cbs_code = rep(2511L, 3L),
    year = c(1954L, 1950L, 1952L),
    food_share = c(0.8, 0.4, NA_real_)
  )
  sh_out <- whep:::.fill_share_columns(sh_dt)
  expect_equal(sh_out$year, c(1950L, 1952L, 1954L))
  expect_equal(sh_out$food_share, c(0.4, 0.6, 0.8), tolerance = 1e-12)
  expect_equal(nrow(whep:::.fill_share_columns(sh_dt[0L])), 0L)
})

test_that(".apply_filled_shares never overwrites observed values and validates seed_backcast", {
  w_dt <- data.table::data.table(
    domestic_supply = c(100, 200, NA_real_),
    production = c(100, 400, 300),
    area_ha = c(50, 100, NA_real_),
    food = c(99, NA_real_, NA_real_),
    feed = c(NA_real_, 10, NA_real_),
    other_uses = c(NA_real_, NA_real_, NA_real_),
    processing = c(NA_real_, NA_real_, NA_real_),
    processing_primary = c(NA_real_, NA_real_, NA_real_),
    seed = c(5, NA_real_, NA_real_),
    food_share = c(0.5, 0.5, 0.5),
    feed_share = c(0.1, 0.1, 0.1),
    other_uses_share = c(0.05, 0.05, 0.05),
    processing_share = c(0.02, 0.02, 0.02),
    processing_primary_share = c(0, 0, 0),
    seed_rate = c(0.1, 0.1, 0.1)
  )
  snap <- serialize(w_dt, NULL)
  a_area <- whep:::.apply_filled_shares(w_dt, "area_rate")
  a_prod <- whep:::.apply_filled_shares(w_dt, "production_share")
  expect_identical(serialize(w_dt, NULL), snap)

  # Observed row 1 food (99) & seed (5), row 2 feed (10) stay intact.
  expect_equal(a_area$food, c(99, 100, NA_real_))
  expect_equal(a_area$feed, c(10, 10, NA_real_))
  expect_equal(a_area$other_uses, c(5, 10, NA_real_))
  expect_equal(a_area$processing, c(2, 4, NA_real_))
  expect_equal(a_area$seed, c(5, 10, NA_real_))
  expect_equal(a_prod$seed, c(5, 40, 30))

  expect_error(
    whep:::.apply_filled_shares(w_dt, "bad_method"),
    class = "rlang_error"
  )
})

# -- Proxy key builders, RoW weighting & legacy proxy growth ------------------

test_that("proxy key helpers map ISO3, build RoW member sums, and weight GDPpc", {
  expect_identical(whep:::.rest_of_world_code(), 999L)
  expect_identical(whep:::.rest_of_world_polity_code(), "ROW-1850-2025")
  expect_equal(whep:::.cbs_aggregate_proxy_choices(), c("member_sum", "none"))

  row_ac <- whep:::.rest_of_world_member_codes()
  row_pc <- whep:::.row_member_polity_codes()
  expect_gt(length(row_ac), 10L)
  expect_gt(length(row_pc), 10L)
  expect_false(999L %in% row_ac)
  expect_false("ROW-1850-2025" %in% row_pc)

  # .proxy_area_key drops pre-existing area_code and does not mutate caller DT.
  iso_dt <- data.table::data.table(
    year = c(1950L, 1950L, 1950L),
    iso3c = c("ESP", "GNQ", "ZZZ"),
    area_code = c(-1L, -2L, -3L),
    pop = c(1000, 100, 50)
  )
  snap_i <- serialize(iso_dt, NULL)
  ak <- whep:::.proxy_area_key(iso_dt, "iso3c")
  expect_identical(serialize(iso_dt, NULL), snap_i)
  expect_true(203L %in% ak$area_code)
  expect_true(61L %in% ak$area_code)

  # .proxy_polity_key drops unmapped ("ZZZ"); .proxy_bucket_key appends 999L.
  pk <- whep:::.proxy_polity_key(iso_dt, "iso3c")
  expect_false(anyNA(pk$polity_code))
  expect_true("ESP-1800-2025" %in% pk$polity_code)

  bk <- whep:::.proxy_bucket_key(iso_dt, "iso3c")
  expect_true(203L %in% bk$area_code)
  expect_true(999L %in% bk$area_code)
  expect_equal(bk$pop[bk$area_code == 999L], 100)

  # .proxy_pop_polity_dt: NULL / 0-row, reporting_polity_code, pop-weighted gdppc.
  p_null <- whep:::.proxy_pop_polity_dt(
    NULL,
    "member_sum",
    include_gdppc = TRUE
  )
  expect_equal(nrow(p_null), 0L)
  expect_named(p_null, c("year", "polity_code", "pop", "gdppc"))

  p_rep <- tibble::tibble(
    year = c(1950L, 1950L, 1950L),
    reporting_polity_code = c(
      "GNQ-1886-1968",
      "SYR-1946-1967",
      "ESP-1800-2025"
    ),
    pop = c(100, 300, 1000),
    gdppc = c(1000, 3000, NA_real_)
  )
  pop_w <- whep:::.proxy_pop_polity_dt(
    p_rep,
    "member_sum",
    include_gdppc = TRUE
  )
  row_r <- pop_w[pop_w$polity_code == "ROW-1850-2025"]
  esp_r <- pop_w[pop_w$polity_code == "ESP-1800-2025"]
  expect_equal(row_r$pop, 400)
  expect_equal(row_r$gdppc, (100 * 1000 + 300 * 3000) / 400, tolerance = 1e-12)
  expect_true(is.na(esp_r$gdppc))

  # Missing GDPpc column still emits NA_real_ gdppc when requested.
  pop_nogdp <- whep:::.proxy_pop_polity_dt(
    dplyr::select(p_rep, -"gdppc"),
    "none",
    include_gdppc = TRUE
  )
  expect_false("ROW-1850-2025" %in% pop_nogdp$polity_code)
  expect_true(all(is.na(pop_nogdp$gdppc)))

  # Legacy iso3c input with include_gdppc = TRUE.
  iso_gdp <- tibble::tibble(
    year = c(1950L, 1950L),
    iso3c = c("ESP", "GNQ"),
    pop = c(1000, 200),
    GDPpc = c(2000, 500)
  )
  pop_iso <- whep:::.proxy_pop_polity_dt(
    iso_gdp,
    "member_sum",
    include_gdppc = TRUE
  )
  expect_equal(pop_iso$gdppc[pop_iso$polity_code == "ESP-1800-2025"], 2000)
  expect_equal(pop_iso$gdppc[pop_iso$polity_code == "ROW-1850-2025"], 500)

  # .proxy_land_polity_dt: 0-row drops area_code; "none" removes ROW.
  land_0 <- tibble::tibble(
    year = integer(),
    area_code = integer(),
    agriland = double()
  )
  l0 <- whep:::.proxy_land_polity_dt(land_0, "member_sum")
  expect_equal(nrow(l0), 0L)
  expect_true("polity_code" %in% names(l0))
  expect_false("area_code" %in% names(l0))

  land_row <- tibble::tibble(
    year = c(1950L, 1950L),
    polity_code = c("ESP-1800-2025", "ROW-1850-2025"),
    agriland = c(50, 20)
  )
  l_none <- whep:::.proxy_land_polity_dt(land_row, "none")
  expect_equal(l_none$polity_code, "ESP-1800-2025")
})

test_that(".proxy_growth_vec, .fill_proxies_legacy_dt, and .hist_left_join_dt handle gaps and edges", {
  g_dt <- data.table::data.table(
    year = c(1950L, 1951L, 1953L, 1954L, 1950L, 1951L),
    pop = c(100, 120, 150, 0, 0, 50)
  )
  new_grp <- c(TRUE, FALSE, FALSE, FALSE, TRUE, FALSE)
  yr_step <- c(FALSE, TRUE, FALSE, TRUE, FALSE, TRUE)
  gv <- whep:::.proxy_growth_vec(g_dt, "pop", new_grp, yr_step)
  expect_equal(gv[2L], 0.2, tolerance = 1e-12)
  expect_true(is.na(gv[1L]))
  expect_true(is.na(gv[3L]))
  expect_equal(gv[4L], -1.0, tolerance = 1e-12)
  expect_true(is.na(gv[5L]))
  expect_true(is.na(gv[6L]))
  expect_null(whep:::.proxy_growth_vec(g_dt, "missing_col", new_grp, yr_step))

  # Large internal gap (> 3 yrs -> geometric bridge), non-finite values, and
  # pre-existing source_food match fallback bit-for-bit.
  by_cols <- c("polity_code", "item_cbs", "item_cbs_code")
  dt_gap <- data.table::data.table(
    polity_code = rep("ESP-1800-2025", 8L),
    item_cbs = rep("Wheat and products", 8L),
    item_cbs_code = rep(2511L, 8L),
    year = 1950L:1957L,
    food = c(100, NA, NA, NA, NA, NA, 200, Inf),
    other_uses = c(10, 20, 30, 40, 50, 60, 70, 80),
    feed = c(NA, 50, NA, NA, 80, NA, NA, NaN),
    processing = rep(NA_real_, 8L),
    source_food = c(
      "obs_custom",
      rep(NA_character_, 5L),
      "obs_custom",
      "obs_custom"
    ),
    pop = seq(100, by = 10, length.out = 8L),
    agriland = seq(50, by = 5, length.out = 8L)
  )
  fast <- whep:::.fill_proxies_legacy_dt(data.table::copy(dt_gap), by_cols)
  ref <- whep:::.fill_proxies_legacy_fallback(data.table::copy(dt_gap), by_cols)
  expect_equal(fast$food, ref$food, tolerance = 1e-12)
  expect_equal(fast$feed, ref$feed, tolerance = 1e-12)
  expect_equal(fast$other_uses, ref$other_uses, tolerance = 1e-12)
  expect_identical(fast$source_food, ref$source_food)
  expect_true(all(is.finite(fast$food)))
  expect_equal(fast$source_food[1L], "obs_custom")

  # 0-row DT and duplicate-year group both route cleanly to fallback.
  empty_dt <- dt_gap[0L]
  expect_equal(
    nrow(whep:::.fill_proxies_legacy_dt(empty_dt, by_cols)),
    0L
  )
  dup_dt <- dt_gap[c(1L, 2L, 2L, 7L)]
  dup_dt$food <- c(NA, 100, 110, 200)
  dup_res <- whep:::.fill_proxies_legacy_dt(data.table::copy(dup_dt), by_cols)
  expect_equal(nrow(dup_res), 4L)
  expect_true(is.finite(dup_res$food[1L]))

  # .hist_left_join_dt: no-extra, 0-row rhs, unique rhs, duplicate rhs.
  lhs <- data.table::data.table(year = c(1950L, 1951L), polity_code = "ESP")
  rhs_noex <- data.table::data.table(year = 1950L, polity_code = "ESP")
  expect_identical(
    whep:::.hist_left_join_dt(
      data.table::copy(lhs),
      rhs_noex,
      c("year", "polity_code")
    ),
    lhs
  )
  rhs_0 <- data.table::data.table(
    year = integer(),
    polity_code = character(),
    pop = double()
  )
  j0 <- whep:::.hist_left_join_dt(
    data.table::copy(lhs),
    rhs_0,
    c("year", "polity_code")
  )
  expect_true(all(is.na(j0$pop)))
  expect_type(j0$pop, "double")

  rhs_dup <- data.table::data.table(
    year = c(1950L, 1950L),
    polity_code = c("ESP", "ESP"),
    pop = c(100, 120)
  )
  jd <- whep:::.hist_left_join_dt(
    data.table::copy(lhs),
    rhs_dup,
    c("year", "polity_code")
  )
  expect_equal(nrow(jd), 3L)
})

# -- End-to-end continuity, conservation, residue backcast & finalise edges ---

test_that(".cbs_extend_historical conserves supply-use shares, preserves observations, and integrates residue_backcast", {
  yrs <- 1950L:1962L
  inputs <- .ch_std_inputs(yrs)

  # Wheat has observed pre-1961 production/trade and 1961 balanced shares summing
  # to 1 (0.60 food + 0.20 feed + 0.10 other_uses + 0.10 processing = 1.00).
  # Straw arrives via `inputs$residue_backcast` with `area` column while
  # `cbs_raw0` has NO `area` column (testing automatic area stripping).
  cbs_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,           ~item_cbs_code, ~element,          ~value, ~source,
    1950L, "ESP-1800-2025", "Wheat and products", 2511L,         "production",      400,    "historical_test",
    1950L, "ESP-1800-2025", "Wheat and products", 2511L,         "import",          50,     "historical_test",
    1950L, "ESP-1800-2025", "Wheat and products", 2511L,         "export",          20,     "historical_test",
    1955L, "ESP-1800-2025", "Wheat and products", 2511L,         "production",      500,    "historical_test",
    1955L, "ESP-1800-2025", "Wheat and products", 2511L,         "import",          40,     "historical_test",
    1955L, "ESP-1800-2025", "Wheat and products", 2511L,         "export",          10,     "historical_test",
    1955L, "ESP-1800-2025", "Wheat and products", 2511L,         "food",            320,    "historical_test",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "production",      1000,   "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "domestic_supply", 1000,   "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "food",            600,    "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "feed",            200,    "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "other_uses",      100,    "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "processing",      100,    "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,         "seed",            42,     "FAOSTAT_FBS_Old",
    1962L, "ESP-1800-2025", "Wheat and products", 2511L,         "production",      1050,   "FAOSTAT_FBS_Old",
    1962L, "ESP-1800-2025", "Wheat and products", 2511L,         "stock_variation", -35,    "FAOSTAT_FBS_Old"
  )
  inputs$residue_backcast <- tibble::tribble(
    ~year, ~polity_code,    ~area,   ~item_cbs, ~item_cbs_code, ~element,     ~value, ~source,
    1950L, "ESP-1800-2025", "Spain", "Straw",   2105L,          "production", 250,    "historical_residue",
    1950L, "ESP-1800-2025", "Spain", "Straw",   2105L,          "feed",       200,    "historical_residue"
  )

  res <- suppressMessages(
    whep:::.cbs_extend_historical(cbs_in, inputs, yrs)
  )

  expect_false("area" %in% names(res))
  expect_false("area_code" %in% names(res))

  # 1950 reconstructed domestic supply = 400 + 50 - 20 = 430.
  w50 <- dplyr::filter(
    res,
    .data$year == 1950L,
    .data$item_cbs_code == 2511L
  )
  v50 <- stats::setNames(w50$value, w50$element)
  expect_equal(unname(v50["domestic_supply"]), 430)
  # 1955 food_share = 320 / 530; NOCB carries 320/530 to 1950 while feed/other/
  # processing carry 1961 shares (0.20, 0.10, 0.10).
  expect_equal(unname(v50["food"]), 430 * (320 / 530), tolerance = 1e-10)
  expect_equal(unname(v50["feed"]), 430 * 0.20, tolerance = 1e-10)
  expect_equal(unname(v50["other_uses"]), 430 * 0.10, tolerance = 1e-10)
  expect_equal(unname(v50["processing"]), 430 * 0.10, tolerance = 1e-10)
  # Seed uses area_rate: 42 / area_1961 (210) * area_1950 (100) = 20.
  expect_equal(unname(v50["seed"]), 42 / 210 * 100, tolerance = 1e-10)

  # 1955 observed food (320) stays untouched with original source.
  f55 <- dplyr::filter(
    res,
    .data$year == 1955L,
    .data$item_cbs_code == 2511L,
    .data$element == "food"
  )
  expect_equal(f55$value, 320)
  expect_equal(f55$source, "historical_test")

  # Residue backcast observations stay untouched with original source.
  straw50 <- dplyr::filter(
    res,
    .data$year == 1950L,
    .data$item_cbs_code == 2105L,
    .data$element == "feed"
  )
  expect_equal(straw50$value, 200)
  expect_equal(straw50$source, "historical_residue")

  # Post-1960 stock_variation passes through untouched.
  sv62 <- dplyr::filter(
    res,
    .data$year == 1962L,
    .data$element == "stock_variation"
  )
  expect_equal(sv62$value, -35)
})

test_that(".cbs_extend_historical handles 0-row, post-1960-only, pre-1961-only, and invalid args", {
  inputs <- .ch_std_inputs(1950L:1965L)

  # 0-row cbs_raw0 succeeds across both methods and uncertainty flags.
  empty_cbs <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs = character(),
    item_cbs_code = integer(),
    element = character(),
    value = double(),
    source = character()
  )
  r0_leg <- suppressMessages(whep:::.cbs_extend_historical(
    empty_cbs,
    inputs,
    1950L:1965L,
    backcast_method = "legacy",
    include_uncertainty = FALSE
  ))
  expect_equal(nrow(r0_leg), 0L)
  r0_ssm <- suppressMessages(whep:::.cbs_extend_historical(
    empty_cbs,
    inputs,
    1950L:1965L,
    backcast_method = "ssm_proxy",
    include_uncertainty = TRUE
  ))
  expect_equal(nrow(r0_ssm), 0L)
  expect_true(all(
    c(
      "imputation_status",
      "value_sd_log",
      "value_lower",
      "value_upper"
    ) %in%
      names(r0_ssm)
  ))

  # Post-1960-only window with negative_supply = "abort" returns post rows intact.
  post_only <- tibble::tibble(
    year = 1961L:1962L,
    polity_code = "ESP-1800-2025",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    element = "food",
    value = c(500, 520),
    source = "FAOSTAT_FBS_Old"
  )
  r_post <- suppressMessages(whep:::.cbs_extend_historical(
    post_only,
    inputs,
    1961L:1965L,
    negative_supply = "abort"
  ))
  expect_equal(nrow(r_post), 2L)
  expect_equal(r_post$value, c(500, 520))

  # Pre-1961-only data (no 1961 anchor) backcasts cleanly from 1955 anchor.
  pre_only <- tibble::tibble(
    year = 1955L,
    polity_code = "ESP-1800-2025",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    element = "food",
    value = 300,
    source = "historical_test"
  )
  r_pre <- suppressMessages(whep:::.cbs_extend_historical(
    pre_only,
    inputs,
    1950L:1956L
  ))
  f_pre <- dplyr::filter(r_pre, .data$element == "food") |>
    dplyr::arrange(.data$year)
  expect_equal(f_pre$year, 1950L:1956L)
  expect_equal(f_pre$value[f_pre$year == 1955L], 300)
  expect_true(all(is.finite(f_pre$value) & f_pre$value > 0))

  # .fill_historical_destinies argument validation and restricted access carry.
  r_df <- whep:::.mark_restricted_derived(dplyr::select(pre_only, -"source"))
  f_res <- suppressMessages(whep:::.fill_historical_destinies(
    r_df,
    inputs$primary_cbs_area,
    inputs$gdp_pop,
    inputs$land_areas_wide,
    whep::items_full
  ))
  expect_identical(whep::whep_data_access(f_res), "restricted")

  expect_error(
    whep:::.fill_historical_destinies(
      r_df,
      .ch_empty_pa(),
      .ch_empty_pop(),
      .ch_empty_land(),
      whep::items_full,
      share_overflow = "bogus"
    ),
    class = "rlang_error"
  )
  expect_error(
    whep:::.fill_historical_destinies(
      r_df,
      .ch_empty_pa(),
      .ch_empty_pop(),
      .ch_empty_land(),
      whep::items_full,
      negative_supply = "bogus"
    ),
    class = "rlang_error"
  )
  expect_error(
    whep:::.fill_historical_destinies(
      r_df,
      .ch_empty_pa(),
      .ch_empty_pop(),
      .ch_empty_land(),
      whep::items_full,
      seed_backcast = "bogus"
    ),
    class = "rlang_error"
  )
  expect_error(
    whep:::.fill_historical_destinies(
      r_df,
      .ch_empty_pa(),
      .ch_empty_pop(),
      .ch_empty_land(),
      whep::items_full,
      include_uncertainty = "no"
    ),
    "include_uncertainty"
  )
})

test_that(".finalise_historical handles duplicate items and SSM structural-zero rules 3 and 4", {
  # Duplicate item_cbs in items exercises the merge branch in both methods.
  dup_items <- dplyr::bind_rows(
    whep::items_full,
    dplyr::slice(whep::items_full, 1L)
  )
  wide_s <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,           ~item_cbs_code, ~production, ~domestic_supply, ~import, ~export, ~food, ~feed, ~other_uses, ~processing, ~processing_primary, ~seed,
    1950L, "ESP-1800-2025", "Hops",              677L,           100,         100,              0,       0,       NA,    NA,    NA,          NA,          NA,                  NA,
    1961L, "ESP-1800-2025", "Hops",              677L,           120,         120,              0,       0,       NA,    NA,    NA,          NA,          120,                 NA,
    1950L, "ESP-1800-2025", "Wheat and products", 2511L,         NA,          NA,               50,      NA,      NA,    NA,    NA,          NA,          NA,                  NA
  )

  r_leg <- whep:::.finalise_historical(
    wide_s,
    dup_items,
    backcast_method = "legacy"
  )
  expect_gt(nrow(r_leg), 0L)

  r_ssm <- whep:::.finalise_historical(
    wide_s,
    dup_items,
    backcast_method = "ssm_proxy",
    include_uncertainty = TRUE
  )
  # Hops (in .cbs_pp_items()) has positive processing_primary in 1961, so 1950
  # NA stays missing (omitted), NOT structural_zero.
  hops_pp50 <- dplyr::filter(
    r_ssm,
    .data$year == 1950L,
    .data$item_cbs == "Hops",
    .data$element == "processing_primary"
  )
  expect_equal(nrow(hops_pp50), 0L)

  # Wheat 1950 has only `import` (inactive row for sz_unused): food stays
  # omitted rather than structural_zero, while production (Primary crops) and
  # processing_primary (non-pp item) are structural_zero.
  w_food50 <- dplyr::filter(
    r_ssm,
    .data$year == 1950L,
    .data$item_cbs_code == 2511L,
    .data$element == "food"
  )
  w_pp50 <- dplyr::filter(
    r_ssm,
    .data$year == 1950L,
    .data$item_cbs_code == 2511L,
    .data$element == "processing_primary"
  )
  expect_equal(nrow(w_food50), 0L)
  expect_equal(w_pp50$value, 0)
  expect_equal(w_pp50$imputation_status, "structural_zero")
})

# -- Direct tests for SSM & uncertainty internal helpers ----------------------

test_that("SSM extraction, anchor-window, flag-mapping, and destiny edges work directly", {
  # .cbs_extract_anchor_data filters years [1962, 1975], proxy elements, and area.
  raw_dt <- data.table::data.table(
    year = c(1961L, 1962L, 1965L, 1976L, 1963L, 1964L),
    polity_code = rep("ESP-1800-2025", 6L),
    area = c("Spain", "Spain", "Spain", "Spain", NA_character_, "Spain"),
    item_cbs = rep("Wheat and products", 6L),
    item_cbs_code = rep(2511L, 6L),
    element = c("food", "food", "production", "food", "food", "feed"),
    value = c(100, 110, 500, 150, 120, 40),
    source = rep("FAOSTAT_FBS_Old", 6L),
    fao_flag = c("S", "S", "A", "S", "S", "E")
  )
  anc <- whep:::.cbs_extract_anchor_data(raw_dt, 1950L:1975L, has_area = TRUE)
  expect_equal(nrow(anc), 2L)
  expect_setequal(anc$year, c(1962L, 1964L))
  expect_null(
    whep:::.cbs_extract_anchor_data(raw_dt, 1950L:1961L, has_area = TRUE)
  )

  # .cbs_extract_flag_data combines, drops blanks/NAs, deduplicates, and returns NULL if empty.
  flg <- whep:::.cbs_extract_flag_data(
    raw_dt[seq_len(2L)],
    anc
  )
  expect_equal(nrow(flg), 3L)
  expect_true(all(nzchar(flg$fao_flag)))
  expect_null(whep:::.cbs_extract_flag_data(raw_dt[, -"fao_flag"], NULL))

  # .cbs_anchor_to_wide: long with duplicates + NaN, wide format, and NULL returns.
  by_cols <- c("polity_code", "item_cbs", "item_cbs_code")
  work_w <- data.table::data.table(
    year = 1960L:1961L,
    polity_code = "ESP-1800-2025",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    food = c(NA_real_, 100)
  )
  anc_long <- data.table::data.table(
    year = c(1961L, 1962L, 1962L, 1962L, 1962L),
    polity_code = c(
      "ESP-1800-2025",
      "ESP-1800-2025",
      "ESP-1800-2025",
      "ESP-1800-2025",
      "FRA-1919-2025"
    ),
    item_cbs = rep("Wheat and products", 5L),
    item_cbs_code = rep(2511L, 5L),
    element = c("food", "food", "food", "production", "food"),
    value = c(999, 120, 140, 500, 80)
  )
  aw_long <- whep:::.cbs_anchor_to_wide(anc_long, work_w, by_cols)
  expect_equal(nrow(aw_long), 1L)
  expect_equal(aw_long$year, 1962L)
  expect_equal(aw_long$food, 130)

  anc_wide <- data.table::data.table(
    year = c(1961L, 1963L),
    polity_code = "ESP-1800-2025",
    item_cbs = "Wheat and products",
    item_cbs_code = 2511L,
    food = c(999, 150)
  )
  aw_wide <- whep:::.cbs_anchor_to_wide(anc_wide, work_w, by_cols)
  expect_equal(nrow(aw_wide), 1L)
  expect_equal(aw_wide$year, 1963L)
  expect_equal(aw_wide$food, 150)
  expect_null(whep:::.cbs_anchor_to_wide(anc_wide[1L], work_w, by_cols))
  expect_null(whep:::.cbs_anchor_to_wide(anc_long[4L], work_w, by_cols))

  # .cbs_ssm_anchor_window covers all 5 branches.
  expect_identical(
    whep:::.cbs_ssm_anchor_window(1950L:1965L, rep(1, 16L), c(1970, 1971)),
    c(1970L, 1971L)
  )
  expect_identical(
    whep:::.cbs_ssm_anchor_window(
      1950L:1965L,
      c(rep(NA, 11L), rep(1, 5L)),
      NULL
    ),
    1961L:1965L
  )
  expect_identical(
    whep:::.cbs_ssm_anchor_window(
      1961L:1985L,
      c(rep(NA, 15L), rep(1, 10L)),
      NULL
    ),
    1976L:1980L
  )
  expect_identical(
    whep:::.cbs_ssm_anchor_window(1970L:1975L, rep(10, 6L), NULL),
    1961L:1965L
  )
  expect_identical(
    whep:::.cbs_ssm_anchor_window(1970L:1975L, c(10, rep(NA, 5L)), NULL),
    1961L:1965L
  )

  # .cbs_anchor_flag_vec normalises S/SD/NA -> "A" and keeps E/I.
  sub_f <- data.table::data.table(
    year = 1961L:1965L,
    polity_code = rep("ESP-1800-2025", 5L),
    item_cbs_code = rep(2511L, 5L)
  )
  fd_f <- data.table::data.table(
    year = 1961L:1964L,
    polity_code = rep("ESP-1800-2025", 4L),
    item_cbs_code = rep(2511L, 4L),
    element = rep("food", 4L),
    fao_flag = c("S", "SD", "E", "I")
  )
  expect_equal(
    whep:::.cbs_anchor_flag_vec(sub_f, "food", fd_f),
    c("A", "A", "E", "I", "A")
  )
  expect_null(whep:::.cbs_anchor_flag_vec(sub_f, "feed", fd_f))
  expect_null(whep:::.cbs_anchor_flag_vec(sub_f, "food", NULL))

  # SSM edge cases:
  # 1. Negative appended anchor row is masked while positive anchors backcast.
  # 2. agriland fallback applies ONLY to feed, never to food.
  # 3. All-zero observed series is NOT imputed by SSM.
  frame_e <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,            ~item_cbs_code, ~food,    ~other_uses, ~feed,    ~processing,
    1959L, "ESP-1800-2025", "Wheat and products", 2511L,          NA_real_, NA_real_,    NA_real_, NA_real_,
    1960L, "ESP-1800-2025", "Wheat and products", 2511L,          NA_real_, NA_real_,    NA_real_, NA_real_,
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,          100,      0,           50,       NA_real_,
    1959L, "FRA-1919-2025", "Wheat and products", 2511L,          NA_real_, NA_real_,    NA_real_, NA_real_,
    1961L, "FRA-1919-2025", "Wheat and products", 2511L,          200,      NA_real_,    80,       NA_real_
  )
  anc_neg <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,            ~item_cbs_code, ~element, ~value,
    1962L, "ESP-1800-2025", "Wheat and products", 2511L,          "food",   -50,
    1963L, "ESP-1800-2025", "Wheat and products", 2511L,          "food",   110
  )
  pop_esp <- tibble::tibble(
    year = 1959L:1963L,
    polity_code = "ESP-1800-2025",
    pop = c(90, 95, 100, 105, 110)
  )
  land_fra <- tibble::tibble(
    year = c(1959L, 1961L),
    polity_code = "FRA-1919-2025",
    agriland = c(40, 80)
  )
  res_e <- whep:::.fill_with_proxies(
    frame_e,
    pop_esp,
    land_fra,
    backcast_method = "ssm_proxy",
    anchor_data = anc_neg,
    anchor_window = 1961L:1963L
  )
  esp_e <- dplyr::filter(res_e, .data$polity_code == "ESP-1800-2025")
  fra_e <- dplyr::filter(res_e, .data$polity_code == "FRA-1919-2025")
  expect_true(all(is.finite(esp_e$food) & esp_e$food > 0))
  # All-zero `other_uses` stays NA in pre-1961 (not SSM-imputed).
  expect_true(all(is.na(esp_e$other_uses[esp_e$year < 1961L])))
  # FRA has only agriland: feed is filled (40), food stays NA.
  expect_equal(fra_e$feed[fra_e$year == 1959L], 40, tolerance = 1e-6)
  expect_true(is.na(fra_e$food[fra_e$year == 1959L]))
})

test_that("uncertainty helpers compute exact bounds and attach pre/post status", {
  # .cbs_melt_proxy_sd returns NULL when absent or non-finite, and melts valid SDs.
  sd_dt <- data.table::data.table(
    year = c(1950L, 1951L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_cbs = c("Wheat and products", "Wheat and products"),
    item_cbs_code = c(2511L, 2511L),
    food_sd_log = c(0.25, NA_real_),
    feed_sd_log = c(-1, Inf)
  )
  expect_null(
    whep:::.cbs_melt_proxy_sd(
      sd_dt[, .(year, polity_code, item_cbs, item_cbs_code)],
      "polity_code"
    )
  )
  melted <- whep:::.cbs_melt_proxy_sd(sd_dt, "polity_code")
  expect_equal(nrow(melted), 1L)
  expect_equal(melted$element, "food")
  expect_equal(melted[["..sd_log"]], 0.25)

  # .cbs_compute_unc_bounds exact formula at 0.90 and 0.95 + zero/neg/NA/int edges.
  u_dt <- data.table::data.table(
    value = c(100L, 0L, -20L, NA_integer_, 50L),
    value_sd_log = c(0.2, 0.5, 0.1, 0.2, NA_real_)
  )
  u90 <- whep:::.cbs_compute_unc_bounds(data.table::copy(u_dt), level = 0.90)
  u95 <- whep:::.cbs_compute_unc_bounds(data.table::copy(u_dt), level = 0.95)
  z90 <- stats::qnorm(0.95)
  expect_equal(u90$value_lower[1L], 100 * exp(-z90 * 0.2), tolerance = 1e-12)
  expect_equal(u90$value_upper[1L], 100 * exp(z90 * 0.2), tolerance = 1e-12)
  expect_lt(u95$value_lower[1L], u90$value_lower[1L])
  expect_gt(u95$value_upper[1L], u90$value_upper[1L])
  # Zero forces sd = 0, lower = 0, upper = 0; negative & NA leave bounds NA.
  expect_equal(
    c(u90$value_sd_log[2L], u90$value_lower[2L], u90$value_upper[2L]),
    c(0, 0, 0)
  )
  expect_true(is.na(u90$value_lower[3L]) && is.na(u90$value_upper[3L]))
  expect_equal(u90$value_sd_log[3L], 0.1)
  expect_true(is.na(u90$value_lower[4L]) && is.na(u90$value_lower[5L]))

  # .cbs_flag_to_sd maps known flags, falls back to 0.15 for unknown/NA, accepts factor.
  f_sds <- whep:::.cbs_flag_to_sd(factor(c("A", "E", "ZZZ", NA)))
  expect_equal(f_sds[1L], 0.03, tolerance = 1e-12)
  expect_gt(f_sds[2L], f_sds[1L])
  expect_equal(f_sds[3L], 0.15, tolerance = 1e-12)
  expect_equal(f_sds[4L], 0.15, tolerance = 1e-12)

  # .cbs_attach_pre_unc & .cbs_attach_post_unc: 0-row and non-empty branches.
  pre0 <- data.table::data.table(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    element = character(),
    value = double()
  )
  p0_out <- whep:::.cbs_attach_pre_unc(data.table::copy(pre0), logical())
  expect_equal(nrow(p0_out), 0L)
  expect_true(all(
    c("imputation_status", "value_sd_log", "value_lower", "value_upper") %in%
      names(p0_out)
  ))

  pre_dt <- data.table::data.table(
    year = c(1950L, 1950L, 1950L, 1950L),
    polity_code = rep("ESP-1800-2025", 4L),
    item_cbs_code = rep(2511L, 4L),
    element = c("food", "feed", "seed", "other_uses"),
    value = c(100, 0, 0, 50),
    imputation_status = c(
      "observed",
      "observed",
      "structural_zero",
      "observed"
    ),
    value_sd_log = c(NA_real_, NA_real_, 0, 0.3)
  )
  flg_pre <- data.table::data.table(
    year = 1950L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    element = "food",
    fao_flag = "A"
  )
  pre_out <- whep:::.cbs_attach_pre_unc(
    data.table::copy(pre_dt),
    pre_is_obs = c(TRUE, TRUE, FALSE, FALSE),
    flag_data = flg_pre
  )
  expect_equal(
    pre_out$imputation_status,
    c("observed", "published_zero", "structural_zero", "imputed")
  )
  expect_equal(pre_out$value_sd_log, c(0.03, 0, 0, 0.3), tolerance = 1e-12)

  post0 <- whep:::.cbs_attach_post_unc(data.table::copy(pre0))
  expect_equal(nrow(post0), 0L)
  expect_true("value_upper" %in% names(post0))

  post_noflg <- data.table::data.table(value = c(100, 0, -10))
  pn_out <- whep:::.cbs_attach_post_unc(data.table::copy(post_noflg))
  expect_equal(
    pn_out$imputation_status,
    c("observed", "published_zero", "observed")
  )
  expect_equal(pn_out$value_sd_log, c(0.15, 0, 0.15), tolerance = 1e-12)
  expect_true(is.na(pn_out$value_lower[3L]))
})

# -- Mechanical regression tests for cbs_history bugs -------------------------

test_that(".proxy_land_polity_dt and .fill_with_proxies handle NULL land_wide", {
  l_null <- whep:::.proxy_land_polity_dt(NULL, "member_sum")
  expect_equal(nrow(l_null), 0L)
  expect_named(
    l_null,
    c("year", "polity_code", "Cropland", "Pasture", "agriland")
  )
  expect_type(l_null$year, "integer")
  expect_type(l_null$polity_code, "character")
  expect_type(l_null$agriland, "double")

  # 0-row caller data.table is never mutated in place.
  l0_dt <- data.table::data.table(
    year = integer(),
    area_code = integer(),
    agriland = double()
  )
  snap_l0 <- serialize(l0_dt, NULL)
  l0_out <- whep:::.proxy_land_polity_dt(l0_dt, "member_sum")
  expect_identical(serialize(l0_dt, NULL), snap_l0)
  expect_equal(nrow(l0_out), 0L)
  expect_true(all(c("year", "polity_code", "agriland") %in% names(l0_out)))

  frame <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,            ~item_cbs_code, ~food,    ~other_uses, ~feed,    ~processing,
    1959L, "ESP-1800-2025", "Wheat and products", 2511L,          NA_real_, NA_real_,    NA_real_, NA_real_,
    1960L, "ESP-1800-2025", "Wheat and products", 2511L,          NA_real_, NA_real_,    NA_real_, NA_real_,
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,          100,      NA_real_,    50,       NA_real_
  )
  pop <- tibble::tibble(
    year = 1959L:1961L,
    polity_code = "ESP-1800-2025",
    pop = c(90, 95, 100)
  )

  res_ssm <- whep:::.fill_with_proxies(
    frame,
    pop,
    NULL,
    backcast_method = "ssm_proxy"
  )
  expect_equal(nrow(res_ssm), 3L)
  expect_true(all(is.finite(res_ssm$food) & res_ssm$food > 0))

  res_ssm0 <- whep:::.fill_with_proxies(
    frame[0L, ],
    pop,
    NULL,
    backcast_method = "ssm_proxy"
  )
  expect_equal(nrow(res_ssm0), 0L)

  res_leg <- expect_no_warning(
    whep:::.fill_with_proxies(
      frame,
      pop,
      NULL,
      backcast_method = "legacy"
    )
  )
  expect_equal(res_leg$food, c(90, 95, 100), tolerance = 1e-10)
})

test_that(".cbs_extend_historical keeps area-less residue_backcast when cbs_raw0 has area", {
  cbs_in <- tibble::tribble(
    ~year, ~polity_code,    ~area,          ~item_cbs,            ~item_cbs_code, ~element,          ~value, ~source,
    1950L, "ESP-1800-2025", NA_character_,  "Wheat and products", 2511L,          "food",            999,    "historical_bad",
    1961L, "ESP-1800-2025", "Spain Custom", "Wheat and products", 2511L,          "production",      1000,   "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Spain Custom", "Wheat and products", 2511L,          "domestic_supply", 1000,   "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Spain Custom", "Wheat and products", 2511L,          "food",            600,    "FAOSTAT_FBS_Old"
  )
  rb_dt <- data.table::data.table(
    year = c(1950L, 1950L, 1950L, 1950L),
    polity_code = c(
      "ESP-1800-2025",
      "ESP-1800-2025",
      "FRA-1919-2025",
      NA_character_
    ),
    item_cbs = rep("Straw", 4L),
    item_cbs_code = rep(2105L, 4L),
    element = c("production", "feed", "production", "production"),
    value = c(250, 200, 120, 777),
    source = rep("historical_residue", 4L)
  )
  snap_rb <- serialize(rb_dt, NULL)
  inputs <- .ch_std_inputs(c(1950L, 1961L))
  inputs$residue_backcast <- rb_dt

  res <- suppressMessages(
    whep:::.cbs_extend_historical(cbs_in, inputs, c(1950L, 1961L))
  )
  expect_identical(serialize(rb_dt, NULL), snap_rb)

  esp_straw <- dplyr::filter(
    res,
    .data$year == 1950L,
    .data$polity_code == "ESP-1800-2025",
    .data$item_cbs_code == 2105L,
    .data$element == "feed"
  )
  fra_straw <- dplyr::filter(
    res,
    .data$year == 1950L,
    .data$polity_code == "FRA-1919-2025",
    .data$item_cbs_code == 2105L,
    .data$element == "production"
  )
  expect_equal(nrow(esp_straw), 1L)
  expect_equal(esp_straw$value, 200)
  expect_equal(esp_straw$area, "Spain Custom")
  expect_equal(esp_straw$source, "historical_residue")

  expect_equal(nrow(fra_straw), 1L)
  expect_equal(fra_straw$value, 120)
  expect_equal(fra_straw$area, "France")
  expect_equal(fra_straw$source, "historical_residue")

  # Invalid NA area in cbs_raw0 and NA polity_code in rb stay filtered out.
  expect_false("historical_bad" %in% res$source)
  expect_false(anyNA(res$polity_code))
  expect_false(777 %in% res$value)
})

test_that("cbs_history carries restricted access across auxiliary inputs and empty returns", {
  yrs <- c(1950L, 1961L)
  inputs_base <- .ch_std_inputs(yrs)
  cbs_pub <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,            ~item_cbs_code, ~element,          ~value, ~source,
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,          "production",      1000,   "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,          "domestic_supply", 1000,   "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,          "food",            600,    "FAOSTAT_FBS_Old"
  )
  rb_pub <- tibble::tibble(
    year = 1950L,
    polity_code = "ESP-1800-2025",
    item_cbs = "Straw",
    item_cbs_code = 2105L,
    element = "production",
    value = 250,
    source = "historical_residue"
  )

  # 1. .cbs_extend_historical carries restricted access from any inputs element.
  for (nm in c(
    "residue_backcast",
    "gdp_pop",
    "primary_cbs_area",
    "land_areas_wide"
  )) {
    inp_r <- inputs_base
    inp_r$residue_backcast <- rb_pub
    inp_r[[nm]] <- whep:::.mark_restricted_derived(inp_r[[nm]])
    out_r <- suppressMessages(
      whep:::.cbs_extend_historical(cbs_pub, inp_r, yrs)
    )
    expect_identical(whep::whep_data_access(out_r), "restricted")
  }

  # 2. .fill_historical_destinies carries restricted access from auxiliary inputs.
  df_pub <- dplyr::select(cbs_pub, -"source")
  lk_r <- whep:::.mark_restricted_derived(
    tibble::tibble(polity_code = "ESP-1800-2025", area = "Spain")
  )
  out_f_pop <- suppressMessages(whep:::.fill_historical_destinies(
    df_pub,
    inputs_base$primary_cbs_area,
    whep:::.mark_restricted_derived(inputs_base$gdp_pop),
    inputs_base$land_areas_wide,
    whep::items_full
  ))
  out_f_land <- suppressMessages(whep:::.fill_historical_destinies(
    df_pub,
    inputs_base$primary_cbs_area,
    inputs_base$gdp_pop,
    whep:::.mark_restricted_derived(inputs_base$land_areas_wide),
    whep::items_full
  ))
  out_f_lk <- suppressMessages(whep:::.fill_historical_destinies(
    df_pub,
    inputs_base$primary_cbs_area,
    inputs_base$gdp_pop,
    inputs_base$land_areas_wide,
    whep::items_full,
    complete_years = yrs,
    area_lookup = lk_r
  ))
  expect_identical(whep::whep_data_access(out_f_pop), "restricted")
  expect_identical(whep::whep_data_access(out_f_land), "restricted")
  expect_identical(whep::whep_data_access(out_f_lk), "restricted")

  # 3. .prepare_historical_cbs carries restricted access on all early empty returns.
  r_zero <- whep:::.mark_restricted_derived(tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_cbs_code = integer(),
    value = double()
  ))
  r_outwin <- whep:::.mark_restricted_derived(tibble::tibble(
    year = 1955L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    element = "production",
    value = 10
  ))
  r_unmap <- whep:::.mark_restricted_derived(tibble::tibble(
    year = 1950L,
    area_code = 252L,
    item_cbs_code = 2511L,
    element = "production",
    value = 10
  ))
  expect_identical(
    whep::whep_data_access(whep:::.prepare_historical_cbs(r_zero, 1950L)),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(whep:::.prepare_historical_cbs(r_outwin, 1950L)),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(
      suppressMessages(whep:::.prepare_historical_cbs(r_unmap, 1950L))
    ),
    "restricted"
  )

  # Restricted file path attribute carries across both empty and non-empty reads.
  r_csv <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(
    tibble::tibble(
      year = 1950L,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      element = "production",
      value = 10
    ),
    r_csv
  )
  attr(r_csv, "data_access") <- "restricted"
  expect_identical(
    whep::whep_data_access(
      suppressMessages(whep:::.prepare_historical_cbs(r_csv, 1950L))
    ),
    "restricted"
  )
  expect_identical(
    whep::whep_data_access(whep:::.prepare_historical_cbs(r_csv, 1955L)),
    "restricted"
  )

  # 4. .finalise_historical carries restricted access on legacy & 0-row ssm_proxy.
  w_r <- whep:::.mark_restricted_derived(tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,            ~item_cbs_code, ~production, ~domestic_supply, ~import, ~export, ~food, ~feed, ~other_uses, ~processing, ~processing_primary, ~seed,
    1950L, "ESP-1800-2025", "Wheat and products", 2511L,          100,         100,              0,       0,       60,    NA,    NA,          NA,          NA,                  NA
  ))
  fin_leg <- whep:::.finalise_historical(
    w_r,
    whep::items_full,
    backcast_method = "legacy"
  )
  fin_ssm0 <- whep:::.finalise_historical(
    w_r[0L, ],
    whep::items_full,
    backcast_method = "ssm_proxy"
  )
  expect_identical(whep::whep_data_access(fin_leg), "restricted")
  expect_identical(whep::whep_data_access(fin_ssm0), "restricted")
  expect_true(inherits(fin_ssm0, "whep_restricted_tbl"))
})

test_that(".fill_historical_destinies resolves legacy area_code area_lookup without NA area", {
  yrs <- c(1950L, 1961L)
  inputs <- .ch_std_inputs(yrs)
  lk_leg <- tibble::tibble(area_code = 203L, area = "Spain Legacy")

  df_leg <- tibble::tribble(
    ~year, ~area_code, ~item_cbs,            ~item_cbs_code, ~element,          ~value,
    1961L, 203L,       "Wheat and products", 2511L,          "domestic_supply", 100,
    1961L, 203L,       "Wheat and products", 2511L,          "food",            60
  )
  res_leg <- suppressMessages(whep:::.fill_historical_destinies(
    df_leg,
    inputs$primary_cbs_area,
    inputs$gdp_pop,
    inputs$land_areas_wide,
    whep::items_full,
    complete_years = yrs,
    area_lookup = lk_leg
  ))
  expect_false(anyNA(res_leg$area))
  expect_true(all(res_leg$area == "Spain Legacy"))

  df_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,            ~item_cbs_code, ~element,          ~value,
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,          "domestic_supply", 100,
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,          "food",            60
  )
  res_pol <- suppressMessages(whep:::.fill_historical_destinies(
    df_pol,
    inputs$primary_cbs_area,
    inputs$gdp_pop,
    inputs$land_areas_wide,
    whep::items_full,
    complete_years = yrs,
    area_lookup = lk_leg
  ))
  expect_false(anyNA(res_pol$area))
  expect_true(all(res_pol$area == "Spain Legacy"))
})

test_that(".proxy_land_polity_dt aggregates duplicate (year, polity_code) rows in legacy and ssm_proxy", {
  land_dup <- tibble::tribble(
    ~year, ~polity_code,    ~area,     ~Cropland, ~Pasture, ~agriland,
    1959L, "ESP-1800-2025", "Spain",   20,        20,       40,
    1959L, "ESP-1800-2025", "Spain B", 10,        10,       20,
    1960L, "ESP-1800-2025", "Spain",   45,        45,       90,
    1961L, "ESP-1800-2025", "Spain",   60,        60,       120,
    1959L, "FRA-1919-2025", "France",  NA_real_,  NA_real_, NA_real_,
    1959L, "FRA-1919-2025", "France",  NA_real_,  NA_real_, NA_real_
  )
  agg_l <- whep:::.proxy_land_polity_dt(land_dup, "member_sum")
  expect_equal(anyDuplicated(agg_l, by = c("year", "polity_code")), 0L)
  esp59 <- agg_l[agg_l$year == 1959L & agg_l$polity_code == "ESP-1800-2025"]
  fra59 <- agg_l[agg_l$year == 1959L & agg_l$polity_code == "FRA-1919-2025"]
  expect_equal(esp59$area, "Spain")
  expect_equal(esp59$Cropland, 30)
  expect_equal(esp59$Pasture, 30)
  expect_equal(esp59$agriland, 60)
  expect_true(is.na(fra59$agriland))
  land_dup <- dplyr::select(land_dup, -"area")

  frame <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,            ~item_cbs_code, ~food,    ~other_uses, ~feed,    ~processing,
    1959L, "ESP-1800-2025", "Wheat and products", 2511L,          NA_real_, NA_real_,    NA_real_, NA_real_,
    1960L, "ESP-1800-2025", "Wheat and products", 2511L,          NA_real_, NA_real_,    NA_real_, NA_real_,
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,          100,      NA_real_,    100,      NA_real_
  )
  land_uniq <- tibble::tribble(
    ~year, ~polity_code,    ~Cropland, ~Pasture, ~agriland,
    1959L, "ESP-1800-2025", 30,        30,       60,
    1960L, "ESP-1800-2025", 45,        45,       90,
    1961L, "ESP-1800-2025", 60,        60,       120
  )

  res_leg <- whep:::.fill_with_proxies(
    frame,
    .ch_empty_pop(),
    land_dup,
    backcast_method = "legacy"
  )
  ref_leg <- whep:::.fill_with_proxies(
    frame,
    .ch_empty_pop(),
    land_uniq,
    backcast_method = "legacy"
  )
  expect_equal(nrow(res_leg), nrow(frame))
  expect_equal(res_leg$feed, c(50, 75, 100), tolerance = 1e-10)
  expect_equal(res_leg$feed, ref_leg$feed, tolerance = 1e-12)

  res_ssm <- whep:::.fill_with_proxies(
    frame,
    .ch_empty_pop(),
    land_dup,
    backcast_method = "ssm_proxy"
  )
  ref_ssm <- whep:::.fill_with_proxies(
    frame,
    .ch_empty_pop(),
    land_uniq,
    backcast_method = "ssm_proxy"
  )
  expect_equal(nrow(res_ssm), nrow(frame))
  expect_equal(res_ssm$feed, ref_ssm$feed, tolerance = 1e-12)
  expect_equal(res_ssm$feed[res_ssm$year == 1959L], 50, tolerance = 1e-6)
})

test_that("ssm_proxy uncertainty labels share-imputed pre-1961 zeros as imputed, not published_zero", {
  yrs <- c(1950L, 1951L, 1961L)
  inputs <- .ch_std_inputs(yrs)
  cbs_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,            ~item_cbs_code, ~element,          ~value, ~source,
    1950L, "ESP-1800-2025", "Wheat and products", 2511L,          "production",      100,    "historical_test",
    1950L, "ESP-1800-2025", "Wheat and products", 2511L,          "import",          0,      "historical_test",
    1950L, "ESP-1800-2025", "Wheat and products", 2511L,          "export",          0,      "historical_test",
    1950L, "ESP-1800-2025", "Wheat and products", 2511L,          "other_uses",      0,      "historical_test",
    1951L, "ESP-1800-2025", "Wheat and products", 2511L,          "production",      0,      "historical_test",
    1951L, "ESP-1800-2025", "Wheat and products", 2511L,          "import",          0,      "historical_test",
    1951L, "ESP-1800-2025", "Wheat and products", 2511L,          "export",          0,      "historical_test",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,          "production",      100,    "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,          "domestic_supply", 100,    "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,          "food",            0,      "FAOSTAT_FBS_Old",
    1961L, "ESP-1800-2025", "Wheat and products", 2511L,          "feed",            40,     "FAOSTAT_FBS_Old"
  )

  res <- suppressMessages(whep:::.cbs_extend_historical(
    cbs_in,
    inputs,
    yrs,
    backcast_method = "ssm_proxy",
    include_uncertainty = TRUE
  ))

  # Share-imputed zero via zero share (food 1950) -> imputed.
  f50 <- dplyr::filter(res, .data$year == 1950L, .data$element == "food")
  expect_equal(f50$value, 0)
  expect_equal(f50$source, "historical_fill")
  expect_equal(f50$imputation_status, "imputed")

  # Share-imputed zero via zero supply (feed 1951) -> imputed.
  fd51 <- dplyr::filter(res, .data$year == 1951L, .data$element == "feed")
  expect_equal(fd51$value, 0)
  expect_equal(fd51$source, "historical_fill")
  expect_equal(fd51$imputation_status, "imputed")

  # Truly observed pre-1961 zero (other_uses 1950) -> published_zero.
  ou50 <- dplyr::filter(res, .data$year == 1950L, .data$element == "other_uses")
  expect_equal(ou50$value, 0)
  expect_equal(ou50$source, "historical_test")
  expect_equal(ou50$imputation_status, "published_zero")

  # Never-positive unobserved destiny (processing 1950) -> structural_zero.
  pr50 <- dplyr::filter(res, .data$year == 1950L, .data$element == "processing")
  expect_equal(pr50$value, 0)
  expect_equal(pr50$imputation_status, "structural_zero")
})

test_that(".finalise_historical legacy handles partial-column wide input like ssm_proxy", {
  partial_w <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs,               ~item_cbs_code, ~food,
    1950L, "ESP-1800-2025", "Wheat and products",    2511L,          100L,
    1950L, "ESP-1800-2025", "Bovine Meat",           2731L,          50L,
    1950L, "ESP-1800-2025", "Sugar (Raw Equivalent)", 2542L,         30L
  )
  full_w <- dplyr::mutate(
    partial_w,
    production = NA_real_,
    domestic_supply = NA_real_,
    import = NA_real_,
    export = NA_real_,
    feed = NA_real_,
    other_uses = NA_real_,
    processing = NA_real_,
    processing_primary = NA_real_,
    seed = NA_real_
  )

  res_part <- whep:::.finalise_historical(
    partial_w,
    whep::items_full,
    backcast_method = "legacy"
  )
  res_full <- whep:::.finalise_historical(
    full_w,
    whep::items_full,
    backcast_method = "legacy"
  )
  expect_equal(res_part, res_full)

  bm_prod <- dplyr::filter(
    res_part,
    .data$item_cbs_code == 2731L,
    .data$element == "production"
  )
  sug_prod <- dplyr::filter(
    res_part,
    .data$item_cbs_code == 2542L,
    .data$element == "production"
  )
  expect_equal(bm_prod$value, 0)
  expect_equal(nrow(sug_prod), 0L)

  res_part0 <- whep:::.finalise_historical(
    partial_w[0L, ],
    whep::items_full,
    backcast_method = "legacy"
  )
  expect_equal(nrow(res_part0), 0L)
})

test_that(".exit_cbs_hist_polity does not mutate caller data.table and respects reorder", {
  leg <- tibble::tibble(
    year = 1950L,
    area_code = 203L,
    area = "Spain",
    v = 1
  )
  ctx_leg <- whep:::.enter_cbs_hist_polity(leg, drop_legacy = TRUE)
  dt_in <- data.table::data.table(
    v = 1,
    polity_code = "ESP-1800-2025",
    area = "Spain",
    year = 1950L
  )
  snap <- serialize(dt_in, NULL)

  out_dt <- whep:::.exit_cbs_hist_polity(dt_in, ctx_leg, reorder = TRUE)
  expect_identical(serialize(dt_in, NULL), snap)
  expect_true(data.table::is.data.table(out_dt))
  expect_false("polity_code" %in% names(out_dt))
  expect_equal(out_dt$area_code, 203L)
  expect_equal(names(out_dt), c("year", "area", "area_code", "v"))

  # Dual-key caller data.table retains both keys in expected lead order.
  dual <- tibble::tibble(
    year = 1950L,
    polity_code = "ESP-1800-2025",
    area_code = 203L,
    area = "Spain",
    v = 1
  )
  ctx_dual <- whep:::.enter_cbs_hist_polity(dual, drop_legacy = TRUE)
  snap2 <- serialize(dt_in, NULL)
  out_dual <- whep:::.exit_cbs_hist_polity(dt_in, ctx_dual, reorder = TRUE)
  expect_identical(serialize(dt_in, NULL), snap2)
  expect_equal(
    names(out_dual),
    c("year", "area", "polity_code", "area_code", "v")
  )
})
