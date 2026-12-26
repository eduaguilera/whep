.trade_provenance_cbs <- function() {
  tibble::tribble(
    ~element, ~value,
    "production", 7,
    "food", 62,
    "feed", 1,
    "import", 9,
    "export", 0,
    "stock_variation", -47
  ) |>
    dplyr::mutate(
      year = 2017L,
      area = "Peru",
      polity_code = "PER-1942-2025",
      item_cbs = "Marine Fish, Other",
      item_cbs_code = 2764L,
      source = "FAOSTAT_FBS_New",
      fao_flag = "I"
    )
}

.trade_provenance_record <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,  ~source,          ~fao_flag,
    2017L, "PER-1942-2025", 2764L,          "export", 1253.75, "FishStat_trade", NA_character_
  )
}

.trade_provenance_row <- function(data, element = "export") {
  dplyr::filter(data, .data$element == .env$element)
}

test_that("trade replacement keeps the winning record's provenance", {
  cbs <- .trade_provenance_cbs()
  record <- .trade_provenance_record()
  out <- whep:::.cbs_impute_trade(cbs, record)
  row <- .trade_provenance_row(out)
  expect_equal(row$value, record$value)
  expect_identical(row$source, "FishStat_trade")
  expect_true(is.na(row$fao_flag))
  expect_identical(.trade_provenance_row(out, "import")$fao_flag, "I")

  record$source <- "FAOSTAT_trade"
  record$fao_flag <- "A"
  cbs$value[cbs$element == "export"] <- NA_real_
  row <- whep:::.cbs_impute_trade(cbs, record) |> .trade_provenance_row()
  expect_equal(row$value, record$value)
  expect_identical(row$source, "FAOSTAT_trade")
  expect_identical(row$fao_flag, "A")
})

test_that("retained CBS trade keeps its own source and flag", {
  cbs <- .trade_provenance_cbs()
  record <- .trade_provenance_record()
  row <- whep:::.cbs_impute_trade(cbs, record, trade_zero = "keep") |>
    .trade_provenance_row()
  expect_equal(row$value, 0)
  expect_identical(row$source, "FAOSTAT_FBS_New")
  expect_identical(row$fao_flag, "I")
  cbs$value[cbs$element == "export"] <- 15
  row <- whep:::.cbs_impute_trade(cbs, record) |> .trade_provenance_row()
  expect_equal(row$value, 15)
  expect_identical(row$source, "FAOSTAT_FBS_New")
  expect_identical(row$fao_flag, "I")
})

test_that("missing record metadata never inherits a displaced observation", {
  record <- .trade_provenance_record() |>
    dplyr::select(-source, -fao_flag)
  row <- whep:::.cbs_impute_trade(.trade_provenance_cbs(), record) |>
    .trade_provenance_row()
  expect_equal(row$value, record$value)
  expect_true(is.na(row$source))
  expect_true(is.na(row$fao_flag))
})

test_that("trade provenance survives the complete fixing cascade", {
  cbs <- .trade_provenance_cbs()
  attr(cbs, ".years") <- 2017L
  attr(cbs, ".fao_trade") <- .trade_provenance_record()
  expect_warning(
    fixed <- whep:::.fix_cbs(cbs),
    class = "whep_export_share_overflow"
  )
  row <- .trade_provenance_row(fixed)
  expect_equal(row$value, 1253.75)
  expect_identical(row$source, "FishStat_trade")
  expect_true(is.na(row$fao_flag))
})

test_that("derived trade cannot masquerade as a reported quantity", {
  cbs <- .trade_provenance_cbs() |>
    dplyr::filter(!.data$element %in% c("import", "export"))
  record <- .trade_provenance_record() |>
    dplyr::mutate(polity_code = "ARM-1991-2025")
  out <- whep:::.cbs_impute_trade(cbs, record)
  import <- .trade_provenance_row(out, "import")
  export <- .trade_provenance_row(out)
  expect_equal(import$value, 56)
  expect_identical(import$source, "trade_balance_residual")
  expect_true(is.na(import$fao_flag))
  expect_equal(export$value, 0)
  expect_identical(export$source, "trade_default_zero")
  expect_true(is.na(export$fao_flag))
})

test_that("FAOSTAT trade aggregation retains agreeing observation flags", {
  trade <- tibble::tribble(
    ~year, ~polity_code,    ~unit, ~element, ~item_code_trade, ~value, ~fao_flag,
    2017L, "PER-1942-2025", "t",   "import", 15,               10,     "A",
    2017L, "PER-1942-2025", "t",   "import", 16,               20,     "A"
  ) |>
    data.table::as.data.table()
  out <- whep:::.aggregate_fao_trade_to_cbs(trade)
  expect_equal(out$value, 30)
  expect_identical(out$source, "FAOSTAT_trade")
  expect_identical(out$fao_flag, "A")
  trade$fao_flag[2] <- "E"
  out <- whep:::.aggregate_fao_trade_to_cbs(trade)
  expect_equal(out$value, 30)
  expect_true(is.na(out$fao_flag))
  trade$fao_flag[2] <- NA_character_
  out <- whep:::.aggregate_fao_trade_to_cbs(trade)
  expect_equal(out$value, 30)
  expect_true(is.na(out$fao_flag))
})

test_that("mass aggregation retains the source composition without inventing flags", {
  trade <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~unit,    ~value, ~source,          ~fao_flag,
    2017L, "PER-1942-2025", 2764L,          "export", "t",      10,     "FAOSTAT_trade",  "A",
    2017L, "PER-1942-2025", 2764L,          "export", "tonnes", 20,     "FishStat_trade", NA_character_
  ) |>
    data.table::as.data.table()
  original <- data.table::copy(trade)
  out <- whep:::.mass_only_trade(trade, "test")
  expect_equal(out$value, 30)
  expect_identical(out$source, "FAOSTAT_trade + FishStat_trade")
  expect_true(is.na(out$fao_flag))
  expect_identical(trade, original)
})

test_that("CBS input combination preserves both trade datasets", {
  fao <- tibble::tribble(
    ~year, ~polity_code,    ~unit, ~element, ~item_code_trade, ~value, ~fao_flag,
    2017L, "PER-1942-2025", "t",   "import", 15,               30,     "A"
  ) |>
    data.table::as.data.table()
  fish <- .trade_provenance_record() |>
    dplyr::select(-source, -fao_flag) |>
    dplyr::mutate(unit = "tonnes") |>
    data.table::as.data.table()
  out <- whep:::.cbs_all_trade(fao, fish)
  expect_equal(out$value, c(30, 1253.75))
  expect_identical(out$source, c("FAOSTAT_trade", "FishStat_trade"))
  expect_identical(out$fao_flag, c("A", NA_character_))
  expect_identical(
    whep:::.cbs_all_trade(fao, NULL),
    whep:::.cbs_all_trade(fao, fish[0L])
  )
  fish$unit <- "An"
  expect_warning(
    kept <- whep:::.cbs_all_trade(fao, fish),
    "not denominated in mass"
  )
  expect_identical(kept, whep:::.cbs_all_trade(fao, NULL))
})

test_that("empty and unknown-source aggregates keep an honest schema", {
  trade <- .trade_provenance_record() |>
    dplyr::mutate(unit = "t", source = NA_character_)
  out <- whep:::.mass_only_trade(trade, "test")
  expect_true(is.na(out$source))
  expect_true(is.na(out$fao_flag))
  expect_equal(out$value, trade$value)
  empty <- whep:::.mass_only_trade(trade[0L, ], "test")
  expect_equal(nrow(empty), 0L)
  expect_identical(empty$source, character())
  expect_identical(empty$fao_flag, character())
})

test_that("vectorised source labels match the scalar rule per key", {
  trade <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~source,      ~fao_flag,
    2017L, "ARM-1991-2025", 10L,            "import", 1,      "b_trade",    "A",
    2017L, "ARM-1991-2025", 10L,            "import", 2,      "a_trade",    "A",
    2017L, "ARM-1991-2025", 10L,            "import", 3,      "b_trade",    "A",
    2017L, "ESP-1800-2025", 10L,            "import", 4,      "a_trade",    "E",
    2017L, "FRA-1919-2025", 10L,            "export", 5,      NA_character_, "A",
    2017L, "FRA-1919-2025", 10L,            "export", 6,      "a_trade",    "A",
    2017L, "DEU-1990-2025", 10L,            "export", 7,      "",           "A",
    2017L, NA_character_,   10L,            "export", 8,      "c_trade",    NA_character_,
    2017L, NA_character_,   10L,            "export", 9,      "a_trade",    NA_character_,
    2017L, "ITA-1946-2025", 10L,            "export", NA,     "c_trade",    "I"
  )
  expected <- trade |>
    dplyr::summarise(
      value = sum(.data$value, na.rm = TRUE),
      source = whep:::.trade_source_label(.data$source),
      .by = dplyr::all_of(whep:::.cbs_trade_keys())
    )
  out <- whep:::.sum_trade_provenance(trade)
  expect_identical(
    dplyr::select(out, -"fao_flag"),
    expected,
    ignore_attr = ".internal.selfref"
  )
  expect_identical(
    out$source,
    c("a_trade + b_trade", "a_trade", NA, NA, "a_trade + c_trade", "c_trade")
  )
  # Flags fold on their own rule, independent of whether the source is known.
  expect_identical(out$fao_flag, c("A", "E", "A", "A", NA, "I"))
})

test_that("source labels past the 52-bit mask match the scalar rule", {
  trade <- tibble::tibble(
    year = 2017L,
    polity_code = rep(c("ARM-1991-2025", "ESP-1800-2025"), c(53L, 1L)),
    item_cbs_code = 10L,
    element = "import",
    value = 1,
    source = c(sprintf("source_%02d", 53:1), NA),
    fao_flag = NA_character_
  )
  out <- whep:::.sum_trade_provenance(trade)
  expect_identical(
    out$source,
    c(paste(sprintf("source_%02d", 1:53), collapse = " + "), NA)
  )
  expect_equal(out$value, c(53, 1))
  expect_identical(
    whep:::.sum_trade_provenance(trade[-1L, ])$source[1],
    paste(sprintf("source_%02d", 1:52), collapse = " + ")
  )
})

test_that("trade provenance aggregation and sources run natively on polity_code", {
  fao_pol <- tibble::tribble(
    ~year, ~polity_code,    ~unit, ~element, ~item_code_trade, ~value, ~fao_flag,
    2017L, "PER-1942-2025", "t",   "import", 15L,              30,     "A"
  ) |>
    data.table::as.data.table()
  fish_pol <- .trade_provenance_record() |>
    dplyr::select(-"source", -"fao_flag") |>
    dplyr::mutate(unit = "tonnes") |>
    data.table::as.data.table()

  expect_identical(
    whep:::.cbs_trade_keys(),
    c("year", "polity_code", "item_cbs_code", "element")
  )
  expect_identical(
    whep:::.cbs_trade_keys(fao_pol),
    c("year", "polity_code", "item_cbs_code", "element")
  )

  all_pol <- whep:::.cbs_all_trade(fao_pol, fish_pol) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$item_cbs_code, .data$element)

  expect_false("area_code" %in% names(all_pol))
  expect_true("polity_code" %in% names(all_pol))
  expect_equal(all_pol$value, c(30, 1253.75))
  expect_identical(all_pol$source, c("FAOSTAT_trade", "FishStat_trade"))
  expect_identical(all_pol$fao_flag, c("A", NA_character_))

  # .cbs_trade_sources() on pure polity_code frames and mixed legacy trade
  before_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2017L, "PER-1942-2025", 2764L,          "import", 9,
    2017L, "PER-1942-2025", 2764L,          "export", 0
  )
  out_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value,
    2017L, "PER-1942-2025", 2764L,          "import", 9,
    2017L, "PER-1942-2025", 2764L,          "export", 1253.75
  )
  lookup_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~source,           ~fao_flag,
    2017L, "PER-1942-2025", 2764L,          "import", "FAOSTAT_FBS_New", "I",
    2017L, "PER-1942-2025", 2764L,          "export", "FAOSTAT_FBS_New", "I"
  )
  trade_pol <- .trade_provenance_record()
  trade_leg <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~element, ~value,  ~source,          ~fao_flag,
    2017L, 170L,       2764L,          "export", 1253.75, "FishStat_trade", NA_character_
  )

  res_pol <- whep:::.cbs_trade_sources(
    out_pol,
    before_pol,
    trade_pol,
    lookup_pol,
    trade_zero = "prefer_record"
  )
  expect_false("area_code" %in% names(res_pol))
  expect_identical(
    res_pol$source[res_pol$element == "export"],
    "FishStat_trade"
  )
  expect_identical(
    res_pol$source[res_pol$element == "import"],
    "FAOSTAT_FBS_New"
  )

  # Boundary-1 resolution when trade record still carries legacy area_code
  res_mixed <- whep:::.cbs_trade_sources(
    out_pol,
    before_pol,
    trade_leg,
    lookup_pol,
    trade_zero = "prefer_record"
  )
  expect_identical(res_mixed, res_pol)
})

test_that(".sum_trade_provenance strips .internal.selfref and carries access", {
  tr <- tibble::tibble(
    year = 2017L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 10L,
    element = "import",
    value = 5,
    source = "a_trade",
    fao_flag = "A"
  )
  out_pub <- whep:::.sum_trade_provenance(tr)
  expect_null(attr(out_pub, ".internal.selfref", exact = TRUE))

  out_empty <- whep:::.sum_trade_provenance(tr[0L, ])
  expect_null(attr(out_empty, ".internal.selfref", exact = TRUE))

  tr_r <- whep::whep_carry_access(
    tr,
    tibble::tibble(data_access = "restricted")
  )
  out_r <- whep:::.sum_trade_provenance(tr_r)
  expect_null(attr(out_r, ".internal.selfref", exact = TRUE))
  expect_identical(whep::whep_data_access(out_r), "restricted")
})

test_that(".sum_trade_provenance validates keys, value, and collisions", {
  tr <- tibble::tibble(
    year = 2017L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 10L,
    element = "import",
    value = 5,
    source = "a_trade",
    fao_flag = "A"
  )
  expect_error(
    whep:::.sum_trade_provenance(
      tr,
      keys = c("year", "polity_code", "item_cbs_code", "bogus_col")
    ),
    class = "whep_missing_column"
  )
  expect_error(
    whep:::.sum_trade_provenance(tr, keys = c("year", "year")),
    "duplicate"
  )
  expect_error(
    whep:::.sum_trade_provenance(tr, keys = character(0)),
    "keys"
  )
  expect_error(
    whep:::.sum_trade_provenance(dplyr::select(tr, -"value")),
    class = "whep_missing_column"
  )
  expect_error(
    whep:::.cbs_trade_keys("not_a_df"),
    "data frame"
  )

  # Key columns named .source_bit or .source_mask must not collide.
  tr_col <- dplyr::mutate(tr, .source_bit = 99L, .source_mask = 77L)
  out_col <- whep:::.sum_trade_provenance(
    tr_col,
    keys = c("year", ".source_bit", ".source_mask")
  )
  expect_identical(out_col$.source_bit, 99L)
  expect_identical(out_col$.source_mask, 77L)
  expect_identical(out_col$source, "a_trade")
})

test_that(".trade_source_label and labels handle factor and empty input", {
  fac <- factor(c("b_src", "a_src"), levels = c("b_src", "a_src"))
  expect_identical(whep:::.trade_source_label(fac), "a_src + b_src")
  expect_identical(whep:::.trade_source_label(character(0)), NA_character_)

  dt_fac <- data.table::data.table(
    year = 2017L,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 10L,
    element = "import",
    source = fac
  )
  lbl <- whep:::.trade_source_labels(dt_fac, whep:::.cbs_trade_keys())
  expect_identical(lbl$source, "a_src + b_src")
})

test_that(".cbs_all_trade carries restricted provenance from fishstat_trade", {
  fao <- tibble::tribble(
    ~year, ~polity_code,    ~unit, ~element, ~item_code_trade, ~value, ~fao_flag,
    2017L, "PER-1942-2025", "t",   "import", 15L,              30,     "A"
  )
  fish_r <- .trade_provenance_record() |>
    dplyr::select(-"source", -"fao_flag") |>
    dplyr::mutate(unit = "tonnes") |>
    whep::whep_carry_access(tibble::tibble(data_access = "restricted"))

  out_both <- whep:::.cbs_all_trade(fao, fish_r)
  expect_identical(whep::whep_data_access(out_both), "restricted")

  out_empty_fish <- whep:::.cbs_all_trade(fao, fish_r[0L, ])
  expect_identical(whep::whep_data_access(out_empty_fish), "restricted")
})

test_that(".cbs_trade_sources handles grouped frames, lookup cols, access", {
  out_g <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~extra,
    2017L, "PER-1942-2025", 2764L,          "export", 100,    "x"
  ) |>
    dplyr::group_by(.data$extra)
  before_g <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~value, ~extra,
    2017L, "PER-1942-2025", 2764L,          "export", 0,      "y"
  ) |>
    dplyr::group_by(.data$extra)
  lookup_extra <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~element, ~source,           ~fao_flag, ~extra,
    2017L, "PER-1942-2025", 2764L,          "export", "FAOSTAT_FBS_New", "I",       "z"
  ) |>
    dplyr::group_by(.data$extra)
  trade_r <- .trade_provenance_record() |>
    whep::whep_carry_access(tibble::tibble(data_access = "restricted"))

  res <- testthat::expect_no_message(
    whep:::.cbs_trade_sources(
      out_g,
      before_g,
      trade_r,
      lookup_extra,
      trade_zero = "prefer_record"
    )
  )
  expect_true("extra" %in% names(res))
  expect_false("extra.x" %in% names(res))
  expect_false("extra.y" %in% names(res))
  expect_identical(res$extra, "x")
  expect_identical(res$source, "FishStat_trade")
  expect_identical(whep::whep_data_access(res), "restricted")

  expect_error(
    whep:::.cbs_trade_sources(
      dplyr::ungroup(out_g),
      dplyr::ungroup(before_g),
      trade_r,
      dplyr::ungroup(lookup_extra),
      trade_zero = "bogus"
    ),
    class = "rlang_error"
  )
})
