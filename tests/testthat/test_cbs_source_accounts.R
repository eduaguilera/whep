test_that("FAO source account components retain units and observation flags", {
  raw <- tibble::tribble(
    ~`Area Code`, ~Area, ~`Item Code`, ~Item, ~Element, ~Unit,
    ~Year, ~Value, ~Flag,
    203L, "Spain", 2563L, "Olives", "Stock Variation", "1000 t",
    2015L, 0, "I",
    203L, "Spain", 2563L, "Olives", "Losses", "1000 t",
    2015L, 402, "I",
    203L, "Spain", 2563L, "Olives", "Residuals", "1000 t",
    2015L, -3113, "I",
    203L, "Spain", 2563L, "Olives", "Tourist consumption", "1000 t",
    2015L, 1, "I"
  )
  testthat::local_mocked_bindings(
    .read_input = function(...) data.table::as.data.table(raw),
    .package = "whep"
  )
  actual <- whep:::.extract_fao("faostat-fbs-new")
  expect_setequal(
    actual$element,
    c("stock_variation", "losses", "residuals", "tourist_consumption")
  )
  expect_equal(actual$value[actual$element == "stock_variation"], 0)
  expect_equal(actual$value[actual$element == "residuals"], -3113000)
  expect_true(all(actual$unit == "tonnes"))
  expect_true(all(actual$fao_flag == "I"))
  expect_true(all(actual$reporting_polity_code == "ESP-1800-2025"))
})

test_that("stock addition enters missing-production reconstruction positively", {
  # production + import - export - stock_variation = domestic_supply, with
  # the stock change an addition: production = 100 - 10 + 5 + 2 = 97.
  accounts <- tibble::tribble(
    ~production, ~import, ~export, ~stock_variation, ~domestic_supply,
    ~food, ~feed, ~seed, ~processing, ~processing_primary, ~other_uses,
    NA_real_, 10, 5, 2, 100, 60, 30, 5, 5, 0, 0
  )
  actual <- whep:::.reestimate_domestic_supply(accounts)
  expect_equal(actual$production, 97)
  expect_equal(actual$stock_variation, 2)
})

test_that("source ledger precedes unit conversion and retains missingness", {
  raw <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~unit, ~value, ~fao_flag,
    2015L, 203L, 2563L, "Stock Variation", "1000 t", 0, "I",
    2020L, 203L, 2563L, "Stock Variation", "1000 t", NA_real_, "I",
    2015L, 203L, 2563L, "Residuals", "1000 t", -3113, "I"
  )
  ledger <- whep:::.cbs_input_account_records(raw, "faostat-fbs-new")
  expect_equal(nrow(ledger), 3L)
  expect_equal(ledger$source_value[ledger$source_element == "Residuals"], -3113)
  expect_true(all(ledger$source_unit == "1000 t"))
  expect_true(all(ledger$reporting_polity_code == "ESP-1800-2025"))
  expect_equal(sum(is.na(ledger$source_value)), 1L)
  expect_false(anyNA(ledger$source_version))
})

test_that("public account restoration keeps losses and source stock separate", {
  model <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~source, ~fao_flag,
    2015L, 203L, 2563L, "production", 100, "model", NA_character_,
    2015L, 203L, 2563L, "import", 10, "model", NA_character_,
    2015L, 203L, 2563L, "export", 5, "model", NA_character_,
    2015L, 203L, 2563L, "stock_variation", 5, "model", NA_character_,
    2015L, 203L, 2563L, "food", 100, "model", NA_character_,
    2015L, 203L, 2563L, "domestic_supply", 100, "model", NA_character_
  )
  observations <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value, ~source, ~fao_flag,
    2015L, 203L, 2563L, "stock_variation", 0, "FAOSTAT_FBS_New", "I",
    2015L, 203L, 2563L, "losses", 4, "FAOSTAT_FBS_New", "I",
    2015L, 203L, 2563L, "residuals", -2, "FAOSTAT_FBS_New", "I"
  )
  model$reporting_polity_code <- "ESP-1800-2025"
  observations$reporting_polity_code <- "ESP-1800-2025"
  actual <- whep:::.cbs_restore_accounts(model, observations)
  expect_equal(actual$value[actual$element == "stock_variation"], 0)
  expect_equal(actual$value[actual$element == "losses"], 4)
  expect_equal(actual$value[actual$element == "residuals"], -2)
  expect_equal(actual$value[actual$element == "balance_discrepancy"], 3)
  # Total physical use: food plus losses; the residual is not a use.
  expect_equal(actual$value[actual$element == "domestic_supply"], 104)
  expect_true(all(actual$method_cbs_account == "source"))
  expect_equal(actual$value[actual$element == "food"], 100)
})

test_that("physical balance and statistical closure are different diagnostics", {
  account <- tibble::tibble(
    year = 2020L,
    area_code = 203L,
    item_cbs_code = 2511L,
    production = 100,
    import = 0,
    stock_withdrawal = 0,
    export = 0,
    food = 100,
    feed = 0,
    seed = 0,
    processing = 0,
    other_uses = 0,
    stock_addition = 0,
    losses = 10,
    tourist_consumption = 5,
    residuals = -15,
    balance_discrepancy = 0
  )
  actual <- whep::check_supply_use_balance(account)
  expect_false(actual$balanced)
  expect_equal(actual$use, 115)
  expect_true(actual$accounting_balanced)
  account$food <- 85
  account$residuals <- 0
  expect_true(whep::check_supply_use_balance(account)$balanced)
})

test_that("old FAO withdrawal-positive stocks normalize without losing raw sign", {
  raw <- tibble::tribble(
    ~`Area Code`, ~Area, ~`Item Code`, ~Item, ~Element, ~Unit,
    ~Year, ~Value, ~Flag,
    203L, "Spain", 2511L, "Wheat and products", "Stock Variation", "1000 tonnes",
    2000L, -1157, "S"
  )
  testthat::local_mocked_bindings(
    .read_input = function(...) data.table::as.data.table(raw),
    .package = "whep"
  )
  actual <- whep:::.extract_fao("faostat-fbs-old")
  expect_equal(actual$value, 1157000)
  expect_equal(attr(actual, "source_accounts")$source_value, -1157)
})

test_that("old cached extracts cannot bypass the stock-sign/source contract", {
  old <- tibble::tibble()
  attr(old, "bucket_members") <- tibble::tibble()
  extracts <- rlang::rep_named(
    c("fbs_new", "fbs_old", "cbs_crops", "cbs_animals"),
    list(old)
  )
  expect_false(whep:::.cbs_reuse_extracts(extracts))
})

test_that("public account policies do not mutate supplied data or its ledger", {
  raw <- readr::read_csv(
    testthat::test_path("fixtures", "fbs_account_spain_2015_2020.csv"),
    show_col_types = FALSE
  )
  testthat::local_mocked_bindings(
    .read_input = function(...) data.table::as.data.table(raw),
    .package = "whep"
  )
  observations <- whep:::.extract_fao("faostat-fbs-new") |>
    tibble::as_tibble() |>
    dplyr::mutate(source = "FAOSTAT_FBS_New")
  model <- whep:::.cbs_impute_trade(observations)
  attr(model, "source_accounts") <- observations
  frozen <- serialize(model, NULL)
  first <- whep::build_commodity_balances(
    start_year = 2015,
    end_year = 2020,
    .fixed_data = model,
    options = whep::cbs_options(method_cbs_account = "balance_residual")
  )
  expect_identical(serialize(model, NULL), frozen)
  repeated <- whep::build_commodity_balances(
    start_year = 2015,
    end_year = 2020,
    .fixed_data = model,
    options = whep::cbs_options(method_cbs_account = "balance_residual")
  )
  expect_identical(serialize(first, NULL), serialize(repeated, NULL))
  expect_identical(serialize(model, NULL), frozen)
})

test_that("an unobserved stock stays NA while the gap stays visible", {
  model <- tibble::tribble(
    ~year, ~item_cbs_code, ~element, ~value, ~source,
    2015L, 2542L, "production", 100, "model",
    2015L, 2542L, "import", 10, "model",
    2015L, 2542L, "export", 5, "model",
    2015L, 2542L, "stock_variation", 15, "model",
    2015L, 2542L, "food", 90, "model",
    2015L, 2542L, "domestic_supply", 90, "model"
  ) |>
    dplyr::mutate(area_code = 110L, reporting_polity_code = "JPN-1952-2025")
  observations <- model[0, ]
  actual <- whep:::.cbs_restore_accounts(model, observations)
  stock <- dplyr::filter(actual, element == "stock_variation")
  expect_true(is.na(stock$value))
  expect_equal(stock$source, "unobserved_stock")
  gap <- dplyr::filter(actual, element == "balance_discrepancy")
  expect_equal(gap$value, 15)
  expect_equal(gap$source, "WHEP_account_reconciliation")
  expect_equal(actual$value[actual$element == "domestic_supply"], 90)
})

test_that("source accounts outside the balance keys are reported, not grown", {
  model <- tibble::tribble(
    ~year, ~item_cbs_code, ~element, ~value, ~source,
    2015L, 2513L, "production", 10, "model",
    2015L, 2513L, "food", 10, "model"
  ) |>
    dplyr::mutate(area_code = 45L, reporting_polity_code = "COM-1975-2025")
  observations <- tibble::tribble(
    ~year, ~item_cbs_code, ~element, ~value, ~source, ~reporting_polity_code,
    2015L, 2513L, "losses", 1, "FAOSTAT_FBS_New", "COM-1975-2025",
    2015L, 2515L, "residuals", -3, "FAOSTAT_FBS_New", "COM-1975-2025"
  )
  actual <- suppressMessages(
    whep:::.cbs_restore_accounts(model, observations)
  )
  expect_equal(nrow(dplyr::count(actual, year, item_cbs_code, element)), 6L)
  expect_false(anyNA(actual$area_code))
  expect_false(2515L %in% actual$item_cbs_code)
  unmatched <- attr(actual, "unmatched_source_accounts")
  expect_equal(unmatched$item_cbs_code, 2515L)
  expect_equal(unmatched$value, -3)
  expect_message(
    whep:::.cbs_restore_accounts(model, observations),
    "outside the calibrated balance keys"
  )
})

test_that("the balance_residual alternative leaves the model untouched", {
  model <- tibble::tribble(
    ~year, ~item_cbs_code, ~element, ~value, ~source,
    2015L, 2563L, "production", 100, "model",
    2015L, 2563L, "stock_variation", -3, "model"
  ) |>
    dplyr::mutate(area_code = 203L, reporting_polity_code = "ESP-1800-2025")
  actual <- whep:::.cbs_restore_accounts(
    model,
    model[0, ],
    "balance_residual"
  )
  expect_equal(dplyr::select(actual, -method_cbs_account), model)
  expect_true(all(actual$method_cbs_account == "balance_residual"))
})

test_that("account-only elements are the three the calibration never sees", {
  expect_setequal(
    whep:::.cbs_account_only_elements(),
    c("losses", "residuals", "tourist_consumption")
  )
  expect_setequal(
    whep:::.cbs_account_elements(),
    c("stock_variation", "losses", "residuals", "tourist_consumption")
  )
})

test_that("the published balance keeps the supplied stock and the residual", {
  raw <- readr::read_csv(
    testthat::test_path("fixtures", "fbs_account_spain_2015_2020.csv"),
    show_col_types = FALSE
  )
  testthat::local_mocked_bindings(
    .read_input = function(...) data.table::as.data.table(raw),
    .package = "whep"
  )
  observations <- whep:::.extract_fao("faostat-fbs-new") |>
    tibble::as_tibble() |>
    dplyr::mutate(source = "FAOSTAT_FBS_New")
  model <- whep:::.cbs_impute_trade(observations)
  attr(model, "source_accounts") <- observations
  olives <- function(method) {
    whep::build_commodity_balances(
      start_year = 2015,
      end_year = 2020,
      .fixed_data = model,
      options = whep::cbs_options(method_cbs_account = method)
    ) |>
      dplyr::filter(item_cbs_code == 2563, year == 2015) |>
      dplyr::select(element, value, source)
  }
  source <- suppressMessages(olives("source"))
  value <- function(data, el) data$value[data$element == el]
  # FAOSTAT's own Stock Variation is zero; the 3.1 Mt gap is its Residuals.
  expect_equal(value(source, "stock_variation"), 0)
  expect_equal(value(source, "losses"), 402000)
  expect_equal(value(source, "residuals"), -3113000)
  # Physical use: calibrated food 34 kt + processing 8,219 kt + losses.
  expect_equal(value(source, "domestic_supply"), 34000 + 8219000 + 402000)
  # What FAOSTAT's own rounding leaves, after its residual: 2 kt.
  expect_equal(value(source, "balance_discrepancy"), 2000)
  # The old contract booked the whole gap, losses included, as a stock draw:
  # 402 kt losses - 3,113 kt residual + 2 kt rounding = -2,709 kt.
  residual <- suppressMessages(olives("balance_residual"))
  expect_equal(value(residual, "stock_variation"), 402000 - 3113000 + 2000)
  expect_false(any(c("losses", "residuals") %in% residual$element))
})

test_that("raw provenance preserves the publisher's domestic supply", {
  raw <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~unit, ~value, ~fao_flag,
    2015L, 203L, 2563L, "Domestic supply quantity", "1000 t", 5543, "I",
    2015L, 203L, 2563L, "Stock Variation", "1000 t", 0, "I",
    2015L, 203L, 2563L, "Residuals", "1000 t", -3113, "I",
  )
  records <- whep:::.cbs_input_account_records(raw, "faostat-fbs-new")
  supply <- dplyr::filter(
    records,
    source_element == "Domestic supply quantity"
  )
  expect_equal(nrow(supply), 1L)
  expect_equal(supply$source_value, 5543)
  expect_equal(supply$source_unit, "1000 t")
  expect_equal(supply$fao_flag, "I")
  expect_equal(supply$source_area_code, 203L)
  expect_equal(supply$source_item_code, 2563L)
  expect_equal(supply$source_alias, "faostat-fbs-new")
  expect_false(anyNA(supply$reporting_polity_code))
  expect_false(anyNA(supply$source_version))
  # This original comparator must not replace calibrated physical use.
  expect_false("domestic_supply" %in% whep:::.cbs_account_elements())
})

test_that(".cbs_input_account_records coerces logical all-NA fao_flag to character", {
  raw <- tibble::tibble(
    year = 2020L,
    area_code = 203L,
    item_cbs_code = 2511L,
    element = "Losses",
    unit = "1000 t",
    value = 10,
    fao_flag = NA
  )
  rec <- whep:::.cbs_input_account_records(raw, "faostat-fbs-new")
  expect_type(rec$fao_flag, "character")
  expect_true(is.na(rec$fao_flag))
})

test_that(".cbs_account_observations runs natively on polity_code with legacy parity", {
  legacy <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element,          ~value, ~source,           ~fao_flag,
    2015L, 203L,       2563L,          "losses",          100,    "FAOSTAT_FBS_Old", "I",
    2015L, 203L,       2563L,          "losses",          402,    "FAOSTAT_FBS_New", "A",
    2015L, 203L,       2563L,          "stock_variation", 0,      "FAOSTAT_FBS_New", "I",
    2015L, 203L,       2563L,          "food",            999,    "FAOSTAT_FBS_New", "A"
  )
  pol <- legacy |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"area_code")

  out_legacy <- whep:::.cbs_account_observations(legacy) |>
    dplyr::arrange(.data$element)
  out_pol <- whep:::.cbs_account_observations(pol) |>
    dplyr::arrange(.data$element)

  expect_false("area_code" %in% names(out_pol))
  expect_false("area_code" %in% names(out_legacy))
  expect_identical(out_pol, out_legacy)
  expect_equal(out_pol$value[out_pol$element == "losses"], 402)
  expect_equal(out_pol$source[out_pol$element == "losses"], "FAOSTAT_FBS_New")

  empty_pol <- whep:::.cbs_account_observations(
    dplyr::filter(pol, .data$element == "food")
  )
  expect_equal(nrow(empty_pol), 0L)
  expect_false("area_code" %in% names(empty_pol))
  expect_true("polity_code" %in% names(empty_pol))
})

test_that(".cbs_restore_accounts runs natively on polity_code-only inputs", {
  model_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value, ~source, ~fao_flag,
    2015L, "ESP-1800-2025", 2563L,          "production",      100,    "model", NA_character_,
    2015L, "ESP-1800-2025", 2563L,          "import",          10,     "model", NA_character_,
    2015L, "ESP-1800-2025", 2563L,          "export",          5,      "model", NA_character_,
    2015L, "ESP-1800-2025", 2563L,          "stock_variation", 5,      "model", NA_character_,
    2015L, "ESP-1800-2025", 2563L,          "food",            100,    "model", NA_character_,
    2015L, "ESP-1800-2025", 2563L,          "domestic_supply", 100,    "model", NA_character_
  )
  obs_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~value, ~source,           ~fao_flag,
    2015L, "ESP-1800-2025", 2563L,          "stock_variation", 0,      "FAOSTAT_FBS_New", "I",
    2015L, "ESP-1800-2025", 2563L,          "losses",          4,      "FAOSTAT_FBS_New", "I",
    2015L, "ESP-1800-2025", 2563L,          "residuals",       -2,     "FAOSTAT_FBS_New", "I"
  )

  out_pol <- whep:::.cbs_restore_accounts(model_pol, obs_pol) |>
    dplyr::arrange(.data$element)
  out_rep <- whep:::.cbs_restore_accounts(
    dplyr::rename(model_pol, reporting_polity_code = "polity_code"),
    dplyr::rename(obs_pol, reporting_polity_code = "polity_code")
  ) |>
    dplyr::arrange(.data$element)

  expect_false("area_code" %in% names(out_pol))
  expect_true("polity_code" %in% names(out_pol))
  expect_equal(out_pol$element, out_rep$element)
  expect_equal(out_pol$value, out_rep$value)
  expect_equal(out_pol$value[out_pol$element == "balance_discrepancy"], 3)
  expect_equal(out_pol$value[out_pol$element == "domestic_supply"], 104)

  # Empty reporting_polity_code ledger aligns cleanly onto polity_code model
  empty_obs <- whep:::.cbs_account_ledger(NULL)
  out_empty <- whep:::.cbs_restore_accounts(model_pol, empty_obs)
  expect_true(is.na(out_empty$value[out_empty$element == "stock_variation"]))
})

test_that(".cbs_input_account_records accepts pure polity_code input", {
  raw_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element,          ~unit,    ~value, ~fao_flag,
    2015L, "ESP-1800-2025", 2563L,          "Stock Variation", "1000 t", 0,      "I",
    2015L, "ESP-1800-2025", 2563L,          "Residuals",       "1000 t", -3113,  "I"
  )
  rec_pol <- whep:::.cbs_input_account_records(raw_pol, "faostat-fbs-new")
  expect_equal(nrow(rec_pol), 2L)
  expect_true(all(rec_pol$reporting_polity_code == "ESP-1800-2025"))
  expect_true(all(is.na(rec_pol$source_area_code)))
  expect_equal(
    rec_pol$source_value[rec_pol$source_element == "Residuals"],
    -3113
  )
})

test_that(".cbs_restore_accounts handles empty models, mixed key types, and explicit NA", {
  empty_model <- tibble::tibble(
    year = integer(),
    reporting_polity_code = character(),
    item_cbs_code = integer(),
    element = character(),
    value = double(),
    source = character()
  )
  empty_obs <- whep:::.cbs_account_ledger(NULL)
  out_empty <- whep:::.cbs_restore_accounts(empty_model, empty_obs)
  expect_equal(nrow(out_empty), 0L)
  expect_true(all(c("fao_flag", "method_cbs_account") %in% names(out_empty)))

  model_int <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_cbs_code, ~element,     ~value, ~source,
    2015L, "ESP-1800-2025",        2511L,          "production", 100,    "m",
    2015L, "ESP-1800-2025",        2511L,          "food",       NA_real_, "m",
    2015L, "FRA-1919-2025",        2511L,          "production", 50,     "m",
    2015L, "FRA-1919-2025",        2511L,          "food",       40,     "m"
  )
  obs_dbl <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_cbs_code, ~element,          ~value,   ~source,
    2015,  "ESP-1800-2025",        2511,           "stock_variation", NA_real_, "obs",
    2015,  "FRA-1919-2025",        2511,           "losses",          5,        "obs",
    2015,  "DEU-1990-2025",        2511,           "losses",          9,        "obs"
  )
  out <- suppressMessages(whep:::.cbs_restore_accounts(model_int, obs_dbl))
  esp_ds <- out$value[
    out$reporting_polity_code == "ESP-1800-2025" &
      out$element == "domestic_supply"
  ]
  fra_ds <- out$value[
    out$reporting_polity_code == "FRA-1919-2025" &
      out$element == "domestic_supply"
  ]
  fra_disc <- out$value[
    out$reporting_polity_code == "FRA-1919-2025" &
      out$element == "balance_discrepancy"
  ]
  expect_true(is.na(esp_ds))
  expect_equal(fra_ds, 45)
  expect_equal(fra_disc, 5)
  expect_equal(nrow(attr(out, "unmatched_source_accounts")), 1L)
  expect_true(is.na(out$value[
    out$reporting_polity_code == "FRA-1919-2025" &
      out$element == "stock_variation"
  ]))
})

test_that("source account helpers preserve DT immutability and carry access", {
  model_dt <- data.table::data.table(
    year = c(2015L, 2015L),
    reporting_polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_cbs_code = c(2511L, 2511L),
    element = c("production", "food"),
    value = c(100, 90),
    source = c("m", "m"),
    fao_flag = c("A", "A")
  )
  obs_dt <- data.table::data.table(
    year = 2015L,
    reporting_polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    element = "losses",
    value = 4,
    source = "FAOSTAT_FBS_New",
    fao_flag = "I"
  )
  m_snap <- serialize(model_dt, NULL)
  o_snap <- serialize(obs_dt, NULL)
  out <- whep:::.cbs_restore_accounts(model_dt, obs_dt)
  expect_identical(serialize(model_dt, NULL), m_snap)
  expect_identical(serialize(obs_dt, NULL), o_snap)
  out_snap <- serialize(out, NULL)
  data.table::setorderv(model_dt, "value")
  expect_identical(serialize(out, NULL), out_snap)

  model_r <- whep:::.mark_restricted_derived(data.table::copy(model_dt))
  out_r <- whep:::.cbs_restore_accounts(model_r, obs_dt)
  expect_identical(whep::whep_data_access(out_r), "restricted")

  tot_r <- whep:::.cbs_account_totals(
    out_r,
    c("year", "reporting_polity_code", "item_cbs_code")
  )
  expect_identical(whep::whep_data_access(tot_r), "restricted")
  expect_equal(tot_r$domestic_supply, 94)
  expect_equal(tot_r$balance_discrepancy, 6)

  raw_r <- whep:::.mark_restricted_derived(data.table::data.table(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    element = "losses",
    source = "FAOSTAT_FBS_New",
    value = 4,
    fao_flag = "I"
  ))
  obs_r <- whep:::.cbs_account_observations(raw_r)
  expect_identical(whep::whep_data_access(obs_r), "restricted")
})
