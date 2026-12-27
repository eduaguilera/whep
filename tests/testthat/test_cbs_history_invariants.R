# Offline invariant and edge-case tests for historical CBS ingestion
# (`R/cbs_history.R`: `.prepare_historical_cbs()`, `.collapse_cbs_hist_polity()`)
# and source priority ranking (`R/cbs_sources.R`: `.cbs_source_rank()`,
# `.collapse_cbs_observations()`). Complementary to `test_cbs_history.R`,
# `test_cbs_history_polity.R`, and `test_cbs_sources.R`.

test_that(".prepare_historical_cbs validates single missing columns, path vectors, extensions, and DT immutability", {
  # Missing only `year` names `year` without falsely flagging `value`.
  no_year <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    value = 100
  )
  expect_error(
    whep:::.prepare_historical_cbs(no_year, years = 1950L),
    regexp = "Missing:.*year"
  )

  # Missing only `value` names `value`.
  no_val <- tibble::tibble(
    year = 1950L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L
  )
  expect_error(
    whep:::.prepare_historical_cbs(no_val, years = 1950L),
    regexp = "Missing:.*value"
  )

  # Missing both geo and item code aborts with required-column guidance.
  no_geo_item <- tibble::tibble(year = 1950L, value = 10)
  expect_error(
    whep:::.prepare_historical_cbs(no_geo_item, years = 1950L),
    regexp = "missing required CBS columns"
  )

  # Empty or multi-element path vectors abort cleanly.
  expect_error(
    whep:::.prepare_historical_cbs(character(0L), years = 1950L),
    regexp = "single file path"
  )
  expect_error(
    whep:::.prepare_historical_cbs(c("a.csv", "b.csv"), years = 1950L),
    regexp = "single file path"
  )

  # Uppercase .CSV and .PARQUET extensions work and match in-memory tibble.
  raw_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~unit,    ~value, ~source,
    1950L, "ESP-1800-2025", 2511L,          "production", "1000 t", 2.5,    "mitchell"
  )
  csv_up <- withr::local_tempfile(fileext = ".CSV")
  pq_up <- withr::local_tempfile(fileext = ".PARQUET")
  readr::write_csv(raw_tbl, csv_up)
  nanoparquet::write_parquet(raw_tbl, pq_up)

  res_mem <- whep:::.prepare_historical_cbs(raw_tbl, years = 1950L)
  res_csv <- whep:::.prepare_historical_cbs(csv_up, years = 1950L)
  res_pq <- whep:::.prepare_historical_cbs(pq_up, years = 1950L)
  expect_identical(res_csv, res_mem)
  expect_identical(res_pq, res_mem)

  # Caller data.table is never mutated and output is a plain tibble.
  dt_in <- data.table::as.data.table(raw_tbl)
  snap <- serialize(dt_in, NULL)
  res_dt <- whep:::.prepare_historical_cbs(dt_in, years = 1950L)
  expect_identical(serialize(dt_in, NULL), snap)
  expect_s3_class(res_dt, "tbl_df")
  expect_false(data.table::is.data.table(res_dt))
  expect_null(attr(res_dt, ".internal.selfref", exact = TRUE))
  expect_identical(res_dt, res_mem)
})

test_that(".prepare_historical_cbs preserves exact empty schema and column types across zero-row paths", {
  pol_types <- c(
    year = "integer",
    polity_code = "character",
    area = "character",
    item_cbs = "character",
    item_cbs_code = "integer",
    element = "character",
    source = "character",
    value = "double"
  )
  leg_types <- c(
    year = "integer",
    polity_code = "character",
    area = "character",
    area_code = "integer",
    item_cbs = "character",
    item_cbs_code = "integer",
    element = "character",
    source = "character",
    value = "double"
  )

  # NULL and 0-row frames return the canonical 8-column polity-native empty schema.
  e_null <- whep:::.prepare_historical_cbs(NULL, years = 1950L)
  expect_identical(nrow(e_null), 0L)
  expect_identical(vapply(e_null, typeof, character(1L)), pol_types)

  zero_leg <- tibble::tibble(
    year = integer(),
    area_code = integer(),
    item_cbs_code = integer(),
    value = double()
  )
  e_zero <- whep:::.prepare_historical_cbs(zero_leg, years = 1950L)
  expect_identical(nrow(e_zero), 0L)
  expect_identical(vapply(e_zero, typeof, character(1L)), pol_types)

  # Non-empty frames filtered to 0 rows via empty `years` preserve legacy mode.
  pol_row <- tibble::tibble(
    year = 1950L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    element = "production",
    unit = "tonnes",
    value = 100
  )
  e_pol_yr <- whep:::.prepare_historical_cbs(pol_row, years = integer(0L))
  expect_identical(nrow(e_pol_yr), 0L)
  expect_identical(vapply(e_pol_yr, typeof, character(1L)), pol_types)

  leg_row <- tibble::tibble(
    year = 1950L,
    area_code = 203L,
    item_cbs_code = 2511L,
    element = "production",
    unit = "tonnes",
    value = 100
  )
  e_leg_yr <- whep:::.prepare_historical_cbs(leg_row, years = integer(0L))
  expect_identical(nrow(e_leg_yr), 0L)
  expect_identical(vapply(e_leg_yr, typeof, character(1L)), leg_types)
})

test_that(".prepare_historical_cbs coalesces FAOSTAT aliases with exact precedence and drops unparseable strings", {
  # Capitalized Unit, Element, raw_source, item_cbs_name, raw_country alone.
  cap_tbl <- tibble::tribble(
    ~year, ~reporting_polity_code, ~raw_country, ~item_prod_code, ~Element,     ~Unit,    ~value, ~raw_source,
    1950L, "ESP-1800-2025",        "Espana",     " 015 ",         "Production", "1000 t", 3.5,    "mitchell"
  )
  res_cap <- whep:::.prepare_historical_cbs(cap_tbl, years = 1950L)
  expect_identical(nrow(res_cap), 1L)
  expect_identical(res_cap$polity_code, "ESP-1800-2025")
  expect_identical(res_cap$area, "Espana")
  expect_identical(res_cap$item_cbs_code, 2511L)
  expect_identical(res_cap$item_cbs, "Wheat and products")
  expect_identical(res_cap$element, "production")
  expect_identical(res_cap$source, "historical_mitchell")
  expect_equal(res_cap$value, 3500)

  # Primary columns beat fallback columns when non-NA, and fall back on NA.
  prec_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~reporting_polity_code, ~area,     ~area_name,     ~item_cbs_code, ~item_prod_code, ~element,      ~Element,          ~unit,    ~Unit,    ~value, ~source,    ~raw_source,
    1950L, "ESP-1800-2025", "FRA-1919-2025",        "Primary", "FallbackArea", 2511L,          "44",            "food",        "Feed",            "tonnes", "1000 t", 10,     "pri_src",  "fb_src",
    1950L, NA_character_,   "FRA-1919-2025",        NA,        "FallbackArea", NA_integer_,    "44",            NA_character_, "Import Quantity", NA,       "1000 t", 2,      NA,         "fb_src"
  )
  res_prec <- whep:::.prepare_historical_cbs(prec_tbl, years = 1950L) |>
    dplyr::arrange(.data$polity_code)
  expect_identical(nrow(res_prec), 2L)

  esp <- dplyr::filter(res_prec, .data$polity_code == "ESP-1800-2025")
  expect_identical(esp$area, "Primary")
  expect_identical(esp$item_cbs_code, 2511L)
  expect_identical(esp$element, "food")
  expect_identical(esp$source, "historical_pri_src")
  expect_equal(esp$value, 10)

  fra <- dplyr::filter(res_prec, .data$polity_code == "FRA-1919-2025")
  expect_identical(fra$area, "FallbackArea")
  expect_identical(fra$item_cbs_code, 2513L)
  expect_identical(fra$element, "import")
  expect_identical(fra$source, "historical_fb_src")
  expect_equal(fra$value, 2000)

  # Legacy `area_code` beats `polity_area_code` and falls back where NA.
  leg_prec <- tibble::tribble(
    ~year, ~area_code,  ~polity_area_code, ~item_cbs_code, ~element,     ~unit,    ~value, ~source,
    1950L, 203L,        68L,               2511L,          "production", "tonnes", 100,    "src",
    1950L, NA_integer_, 68L,               2511L,          "production", "tonnes", 200,    "src"
  )
  res_leg <- whep:::.prepare_historical_cbs(leg_prec, years = 1950L) |>
    dplyr::arrange(.data$area_code)
  expect_identical(res_leg$area_code, c(68L, 203L))
  expect_identical(res_leg$polity_code, c("FRA-1919-2025", "ESP-1800-2025"))

  # Character numeric strings parse cleanly; unparseable strings drop quietly.
  str_tbl <- tibble::tribble(
    ~year,  ~polity_code,    ~item_cbs_code, ~element,     ~unit,    ~value, ~source,
    "1950", "ESP-1800-2025", "2511",         "production", "tonnes", "12.5", "s",
    "bad",  "ESP-1800-2025", "2511",         "production", "tonnes", "10",   "s",
    "1950", "ESP-1800-2025", "bad",          "production", "tonnes", "10",   "s",
    "1950", "ESP-1800-2025", "2511",         "production", "tonnes", "abc",  "s"
  )
  res_str <- expect_no_warning(
    suppressMessages(whep:::.prepare_historical_cbs(str_tbl, years = 1950L))
  )
  expect_identical(nrow(res_str), 1L)
  expect_identical(res_str$year, 1950L)
  expect_identical(res_str$item_cbs_code, 2511L)
  expect_equal(res_str$value, 12.5)
})

test_that(".prepare_historical_cbs satisfies 1000 t scaling linearity, element defaulting boundary, and all 11 valid elements", {
  # Scaling linearity invariant across normal crops, paddy rice, zero, negative.
  base_vals <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value,  ~source,
    1950L, "ESP-1800-2025", 2511L,          "production",      0.375,   "mitchell",
    1950L, "ESP-1800-2025", 2513L,          "production",      0,       "mitchell",
    1950L, "ESP-1800-2025", 2511L,          "stock_variation", -12.5,   "mitchell",
    1950L, "ESP-1800-2025", 2807L,          "production",      4.2,     "mitchell"
  )
  in_kt <- dplyr::mutate(
    base_vals,
    unit = c("1000 t", " 1000 T ", "1000 tonnes", " 1000 TONNES ")
  )
  in_t <- dplyr::mutate(
    base_vals,
    value = .data$value * 1000,
    unit = c("tonnes", "T", "tonne", "  TONS ")
  )
  out_kt <- whep:::.prepare_historical_cbs(in_kt, years = 1950L) |>
    dplyr::arrange(.data$item_cbs_code, .data$element)
  out_t <- whep:::.prepare_historical_cbs(in_t, years = 1950L) |>
    dplyr::arrange(.data$item_cbs_code, .data$element)

  expect_equal(out_kt$value, out_t$value, tolerance = 1e-10)
  expect_identical(out_kt$element, out_t$element)
  expect_identical(out_kt$source, out_t$source)
  # Paddy rice scaled by 1000 and then milled extraction rate (0.67).
  rice_val <- dplyr::filter(out_kt, .data$item_cbs_code == 2807L)$value
  expect_equal(rice_val, 4.2 * 1000 * whep:::.rice_milled_extraction_rate())

  # Element defaulting boundary: blank/NA element defaults to "production" ONLY
  # when unit normalizes to "tonnes", never when unit is blank/NA or non-mass.
  def_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,      ~unit,         ~value, ~source,
    1950L, "ESP-1800-2025", 2511L,          "",            "1000 t",      1,      "s",
    1950L, "ESP-1800-2025", 2513L,          NA_character_, "",            5,      "s",
    1950L, "ESP-1800-2025", 2513L,          "",            NA_character_, 6,      "s",
    1950L, "ESP-1800-2025", 2513L,          "production",  "kg",          7,      "s",
    1950L, "ESP-1800-2025", 2513L,          "production",  "1000 head",   8,      "s",
    1950L, "ESP-1800-2025", 2513L,          "production",  "",            9,      "s"
  )
  res_def <- suppressMessages(
    whep:::.prepare_historical_cbs(def_tbl, years = 1950L)
  ) |>
    dplyr::arrange(.data$item_cbs_code)
  expect_identical(nrow(res_def), 2L)
  expect_identical(res_def$item_cbs_code, c(2511L, 2513L))
  expect_identical(res_def$element, c("production", "production"))
  expect_equal(res_def$value, c(1000, 9))

  # All 11 valid CBS elements survive; account-only/non-CBS and -Inf drop.
  elems_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,                        ~unit,    ~value, ~source,
    1950L, "ESP-1800-2025", 2511L,          "domestic_supply",               "tonnes", 1,      "s",
    1950L, "ESP-1800-2025", 2511L,          "production",                    "tonnes", 2,      "s",
    1950L, "ESP-1800-2025", 2511L,          "import",                        "tonnes", 3,      "s",
    1950L, "ESP-1800-2025", 2511L,          "export",                        "tonnes", 4,      "s",
    1950L, "ESP-1800-2025", 2511L,          "stock_variation",               "tonnes", -5,     "s",
    1950L, "ESP-1800-2025", 2511L,          "Food supply quantity (tonnes)", "tonnes", 6,      "s",
    1950L, "ESP-1800-2025", 2511L,          "feed",                          "tonnes", 7,      "s",
    1950L, "ESP-1800-2025", 2511L,          "Seed",                          "tonnes", 8,      "s",
    1950L, "ESP-1800-2025", 2511L,          "Other uses (non-food)",         "tonnes", 9,      "s",
    1950L, "ESP-1800-2025", 2511L,          "Processing",                    "tonnes", 10,     "s",
    1950L, "ESP-1800-2025", 2511L,          "processing_primary",            "tonnes", 11,     "s",
    1950L, "ESP-1800-2025", 2511L,          "Losses",                        "tonnes", 12,     "s",
    1950L, "ESP-1800-2025", 2511L,          "Residuals",                     "tonnes", 13,     "s",
    1950L, "ESP-1800-2025", 2511L,          "Tourist consumption",           "tonnes", 14,     "s",
    1950L, "ESP-1800-2025", 2511L,          "food",                          "tonnes", -Inf,   "s"
  )
  res_el <- suppressMessages(
    whep:::.prepare_historical_cbs(elems_tbl, years = 1950L)
  )
  expect_identical(nrow(res_el), 11L)
  expect_setequal(
    res_el$element,
    c(
      "domestic_supply",
      "production",
      "import",
      "export",
      "stock_variation",
      "food",
      "feed",
      "seed",
      "other_uses",
      "processing",
      "processing_primary"
    )
  )
  expect_equal(dplyr::filter(res_el, .data$element == "food")$value, 6)
})

test_that(".prepare_historical_cbs preserves polity_code verbatim, handles hybrid rows, and reports skipped NA area_code", {
  # Polity-native mode: custom polity_code preserved; blank/whitespace dropped;
  # explicit area kept verbatim; blank area resolves via display name/code;
  # unknown item_cbs_code kept iff item_cbs label is given; known canonicalized.
  pol_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~area,          ~item_cbs_code, ~item_cbs,      ~element,     ~unit,    ~value, ~source,
    1950L, "ZZZ-1900-1950", "   ",          2511L,          "Wrong Wheat",  "production", "tonnes", 10,     "s",
    1950L, "ESP-1800-2025", "Custom Spain", 99999L,         "Custom grain", "production", "tonnes", 20,     "s",
    1950L, "ESP-1800-2025", "Custom Spain", 99999L,         NA_character_,  "production", "tonnes", 30,     "s",
    1950L, "",              "Blank Polity", 2511L,          NA_character_,  "production", "tonnes", 40,     "s",
    1950L, "   ",           "Space Polity", 2511L,          NA_character_,  "production", "tonnes", 50,     "s",
    1950L, NA_character_,   "NA Polity",    2511L,          NA_character_,  "production", "tonnes", 60,     "s"
  )
  res_pol <- suppressMessages(
    whep:::.prepare_historical_cbs(pol_tbl, years = 1950L)
  ) |>
    dplyr::arrange(.data$polity_code)

  expect_identical(nrow(res_pol), 2L)
  expect_false("area_code" %in% names(res_pol))
  expect_identical(res_pol$polity_code, c("ESP-1800-2025", "ZZZ-1900-1950"))
  expect_identical(res_pol$area, c("Custom Spain", "ZZZ-1900-1950"))
  expect_identical(res_pol$item_cbs, c("Custom grain", "Wheat and products"))
  expect_equal(res_pol$value, c(20, 10))

  # Hybrid legacy + polity input: explicit polity_code preserved verbatim,
  # blank/whitespace/NA backfilled from (area_code, year), area canonicalized.
  hyb_tbl <- tibble::tribble(
    ~year, ~area_code, ~polity_code,    ~area,         ~item_cbs_code, ~element,     ~unit,    ~value, ~source,
    1950L, 203L,       "CUSTOM-POL",    "CallerLabel", 2511L,          "production", "tonnes", 100,    "s",
    1950L, 68L,        "   ",           "CallerFra",   2511L,          "production", "tonnes", 200,    "s",
    1950L, 231L,       "",              "CallerUsa",   2511L,          "production", "tonnes", 300,    "s"
  )
  res_hyb <- whep:::.prepare_historical_cbs(hyb_tbl, years = 1950L) |>
    dplyr::arrange(.data$area_code)
  expect_true("area_code" %in% names(res_hyb))
  expect_identical(res_hyb$area_code, c(68L, 203L, 231L))
  expect_identical(
    res_hyb$polity_code,
    c("FRA-1919-2025", "CUSTOM-POL", "USA-1959-2025")
  )
  expect_false(any(res_hyb$area == "CallerLabel"))

  # Legacy NA area_code in-window emits whep_inform_historical_no_area and drops
  # (never maps to 999 RoW); out-of-window NA area_code stays silent.
  na_in_win <- tibble::tribble(
    ~year, ~area_code,  ~polity_code,    ~item_cbs_code, ~element,     ~unit,    ~value, ~source,
    1950L, NA_integer_, "TZA-1922-1964", 2511L,          "production", "tonnes", 50,     "s",
    1950L, 203L,        "ESP-1800-2025", 2511L,          "production", "tonnes", 100,    "s"
  )
  expect_message(
    res_skip <- suppressMessages(
      whep:::.prepare_historical_cbs(na_in_win, years = 1950L),
      classes = "cliMessage"
    ),
    class = "whep_inform_historical_no_area",
    regexp = "TZA-1922-1964"
  )
  expect_identical(res_skip$area_code, 203L)
  expect_false(999L %in% res_skip$area_code)

  na_out_win <- tibble::tribble(
    ~year, ~area_code,  ~polity_code,    ~item_cbs_code, ~element,     ~unit,    ~value, ~source,
    1940L, NA_integer_, "TZA-1922-1964", 2511L,          "production", "tonnes", 50,     "s",
    1950L, 203L,        "ESP-1800-2025", 2511L,          "production", "tonnes", 100,    "s"
  )
  msgs <- character()
  res_out <- withCallingHandlers(
    whep:::.prepare_historical_cbs(na_out_win, years = 1950L),
    whep_inform_historical_no_area = function(cnd) {
      msgs <<- c(msgs, conditionMessage(cnd))
      invokeRestart("muffleMessage")
    },
    message = function(cnd) invokeRestart("muffleMessage")
  )
  expect_length(msgs, 0L)
  expect_identical(res_out$area_code, 203L)

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(
      res_hyb,
      columns = c(
        "year",
        "polity_code",
        "area",
        "area_code",
        "item_cbs",
        "item_cbs_code",
        "element",
        "source",
        "value"
      )
    )
    pointblank::expect_col_vals_not_null(
      res_hyb,
      columns = c(
        "year",
        "polity_code",
        "area",
        "area_code",
        "item_cbs_code",
        "element",
        "source",
        "value"
      )
    )
  }
})

test_that(".prepare_historical_cbs duplicate collapse is permutation-invariant with deterministic source tie-breaking", {
  dup_tbl <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,     ~unit,    ~value, ~source,
    1950L, "ESP-1800-2025", 2511L,          "production", "tonnes", 100,    "src_b",
    1950L, "ESP-1800-2025", 2511L,          "production", "1000 t", 0.3,    "historical_src_a",
    1950L, "ESP-1800-2025", 2511L,          "production", "tonnes", 200,    NA_character_,
    1950L, "ESP-1800-2025", 2513L,          "production", "tonnes", 40,     "z_src",
    1950L, "ESP-1800-2025", 2513L,          "production", "tonnes", 60,     "",
    1965L, "ESP-1800-2025", 2807L,          "production", "1000 t", 1,      "src_b",
    1965L, "ESP-1800-2025", 2807L,          "production", "tonnes", 2000,   "src_a"
  )

  ref <- suppressMessages(
    whep:::.prepare_historical_cbs(dup_tbl, years = c(1950L, 1965L))
  ) |>
    dplyr::arrange(
      .data$year,
      .data$polity_code,
      .data$item_cbs_code,
      .data$element
    )

  # Strict key uniqueness invariant.
  keys <- dplyr::distinct(
    ref,
    .data$year,
    .data$polity_code,
    .data$item_cbs_code,
    .data$element
  )
  expect_identical(nrow(ref), nrow(keys))
  expect_identical(nrow(ref), 3L)

  # Exact arithmetic mean of converted values and alphabetical source winner.
  w50 <- dplyr::filter(ref, .data$item_cbs_code == 2511L)
  expect_equal(w50$value, mean(c(100, 300, 200)))
  expect_identical(w50$source, "historical_src_a")

  # Blank source -> "historical_unknown", which beats "historical_z_src".
  b50 <- dplyr::filter(ref, .data$item_cbs_code == 2513L)
  expect_equal(b50$value, 50)
  expect_identical(b50$source, "historical_unknown")

  # Paddy rice converts both rows (0.67 * 1000 and 0.67 * 2000) before mean.
  r65 <- dplyr::filter(ref, .data$item_cbs_code == 2807L)
  expect_equal(
    r65$value,
    mean(c(1000, 2000) * whep:::.rice_milled_extraction_rate()),
    tolerance = 1e-10
  )
  expect_identical(r65$source, "historical_src_a")

  # Permutation invariance across reversed and scrambled row orders.
  perms <- list(
    rev(seq_len(nrow(dup_tbl))),
    c(3L, 1L, 7L, 5L, 2L, 6L, 4L),
    c(6L, 4L, 2L, 7L, 5L, 3L, 1L),
    c(2L, 5L, 1L, 6L, 3L, 4L, 7L)
  )
  for (ord in perms) {
    got <- suppressMessages(
      whep:::.prepare_historical_cbs(dup_tbl[ord, ], years = c(1950L, 1965L))
    ) |>
      dplyr::arrange(
        .data$year,
        .data$polity_code,
        .data$item_cbs_code,
        .data$element
      )
    expect_equal(got, ref, tolerance = 1e-12)
  }
})

test_that(".cbs_source_rank enforces pre-1961 vs post-1961 ordering, boundary years, and vectorisation invariants", {
  # Exact 1960 vs 1961 boundary (plus fractional and NA years).
  hist_src <- rep("historical_mitchell", 7L)
  bd_yrs <- c(1850, 1960, 1960.5, 1961, 1962, 2023, NA_real_)
  expect_identical(
    whep:::.cbs_source_rank(hist_src, bd_yrs),
    c(1L, 1L, 1L, 8L, 8L, 8L, 8L)
  )
  # Scalar NA year treats historical_* as post-1961 (rank 8L), never NA.
  expect_identical(
    whep:::.cbs_source_rank(
      c("historical_a", "FAOSTAT_prod", NA_character_),
      NA_integer_
    ),
    c(8L, 2L, 11L)
  )

  # Strict monotonic tier ordering pre-1961 and post-1961.
  pre_tiers <- c(
    "historical_mitchell",
    "FAOSTAT_prod",
    "FAOSTAT_FBS_New",
    "FAOSTAT_FBS_Old_scaled",
    "FAOSTAT_FBS_Old",
    "FAOSTAT_CBS",
    "FAOSTAT_trade",
    "mean",
    "unknown_source"
  )
  pre_rk <- whep:::.cbs_source_rank(pre_tiers, 1960L)
  expect_true(all(diff(pre_rk) > 0L))

  post_tiers <- c(
    "FAOSTAT_prod",
    "FAOSTAT_FBS_New",
    "FAOSTAT_FBS_Old_scaled",
    "FAOSTAT_FBS_Old",
    "FAOSTAT_CBS",
    "FAOSTAT_trade",
    "historical_mitchell",
    "mean",
    "unknown_source"
  )
  post_rk <- whep:::.cbs_source_rank(post_tiers, 1961L)
  expect_true(all(diff(post_rk) > 0L))

  # Equivalent-tier ties, case sensitivity, and prefix-vs-comma precedence.
  expect_identical(
    whep:::.cbs_source_rank(
      c("FAOSTAT_FBS_New", "FAOSTAT_FBS_New_rebased"),
      1960L
    ),
    c(3L, 3L)
  )
  expect_identical(
    whep:::.cbs_source_rank(
      c("FAOSTAT_FBS_Old_scaled", "FAOSTAT_FBS_Old_rebased"),
      1961L
    ),
    c(4L, 4L)
  )
  expect_identical(
    whep:::.cbs_source_rank(
      c("mean", "FAOSTAT_CBS,FAOSTAT_trade", "FAOSTAT_CBS,historical_a"),
      1960L
    ),
    c(9L, 9L, 9L)
  )
  expect_identical(
    whep:::.cbs_source_rank(
      c("historical_a,historical_b", "historical_"),
      c(1960L, 1961L)
    ),
    c(1L, 8L)
  )
  expect_identical(
    whep:::.cbs_source_rank(
      c("trade_hist", "Historical_mitchell", "", NA_character_),
      1950L
    ),
    c(11L, 11L, 11L, 11L)
  )

  # Year-invariance for all non-historical sources.
  non_hist <- c(
    "FAOSTAT_prod",
    "FAOSTAT_FBS_New",
    "FAOSTAT_FBS_New_rebased",
    "FAOSTAT_FBS_Old_scaled",
    "FAOSTAT_FBS_Old_rebased",
    "FAOSTAT_FBS_Old",
    "FAOSTAT_CBS",
    "FAOSTAT_trade",
    "mean",
    "FAOSTAT_CBS,FAOSTAT_trade",
    "trade_hist",
    "unknown",
    "",
    NA_character_
  )
  base_nh <- whep:::.cbs_source_rank(non_hist, 1961L)
  for (yr in c(1850L, 1960L, 2023L, NA_integer_)) {
    expect_identical(whep:::.cbs_source_rank(non_hist, yr), base_nh)
  }

  # Vectorised year matches elementwise scalar calls; factor matches character;
  # output is always non-NA integer of exact input length.
  mix_src <- c(
    "historical_a",
    "historical_a",
    "FAOSTAT_prod",
    "FAOSTAT_CBS,FAOSTAT_trade",
    NA_character_
  )
  mix_yr <- c(1960L, 1961L, 1960L, 1950L, NA_integer_)
  vec_rk <- whep:::.cbs_source_rank(mix_src, mix_yr)
  elem_rk <- vapply(
    seq_along(mix_src),
    function(i) whep:::.cbs_source_rank(mix_src[i], mix_yr[i]),
    integer(1L)
  )
  expect_type(vec_rk, "integer")
  expect_false(anyNA(vec_rk))
  expect_identical(vec_rk, elem_rk)
  expect_identical(
    whep:::.cbs_source_rank(factor(mix_src), mix_yr),
    vec_rk
  )
  expect_identical(
    whep:::.cbs_source_rank(mix_src, 1960L),
    whep:::.cbs_source_rank(mix_src, rep(1960L, length(mix_src)))
  )
})

test_that(".collapse_cbs_hist_polity and .collapse_cbs_observations flip historical priority at 1961 and are permutation-invariant", {
  obs <- tibble::tribble(
    ~year, ~polity_code,    ~area,   ~item_cbs,            ~item_cbs_code, ~element,     ~value, ~source,
    1960L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,          "production", 90,     "historical_mitchell",
    1960L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,          "production", 110,    "historical_mitchell",
    1960L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,          "production", 200,    "FAOSTAT_prod",
    1961L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,          "production", 90,     "historical_mitchell",
    1961L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,          "production", 110,    "historical_mitchell",
    1961L, "ESP-1800-2025", "Spain", "Wheat and products", 2511L,          "production", 200,    "FAOSTAT_prod",
    1961L, "ESP-1800-2025", "Spain", "Barley and products", 2513L,         "import",     300,    "FAOSTAT_trade",
    1961L, "ESP-1800-2025", "Spain", "Barley and products", 2513L,         "import",     100,    "historical_mitchell",
    1961L, "ESP-1800-2025", "Spain", "Rice and products",  2807L,          "food",       400,    "mean",
    1961L, "ESP-1800-2025", "Spain", "Rice and products",  2807L,          "food",       500,    "unknown_src",
    1961L, "ESP-1800-2025", "Spain", "Rice and products",  2807L,          "food",       150,    "historical_mitchell"
  )

  fns <- list(
    whep:::.collapse_cbs_hist_polity,
    whep:::.collapse_cbs_observations
  )
  for (fn in fns) {
    out <- fn(obs) |>
      dplyr::arrange(.data$year, .data$item_cbs_code, .data$element)
    expect_identical(nrow(out), 4L)
    expect_identical(
      out$source,
      c(
        "historical_mitchell",
        "FAOSTAT_prod",
        "FAOSTAT_trade",
        "historical_mitchell"
      )
    )
    # Within-source mean (90 and 110 -> 100) precedes cross-source selection.
    expect_equal(out$value, c(100, 200, 300, 150))

    # Reversed row order yields identical output.
    rev_out <- fn(obs[rev(seq_len(nrow(obs))), ]) |>
      dplyr::arrange(.data$year, .data$item_cbs_code, .data$element)
    expect_identical(rev_out, out)
  }
})
