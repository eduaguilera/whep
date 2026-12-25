testthat::test_that("get_reindeer_ipcc_coefs returns verified IPCC 2019 and 2006 rows", {
  tbl <- whep::get_reindeer_ipcc_coefs()

  testthat::expect_s3_class(tbl, "tbl_df")
  testthat::expect_equal(nrow(tbl), 20L)
  testthat::expect_setequal(unique(tbl$edition), c("ipcc_2019", "ipcc_2006"))
  testthat::expect_true(all(tbl$species == "Reindeer"))
  testthat::expect_equal(
    nrow(dplyr::distinct(tbl, .data$edition, .data$parameter)),
    nrow(tbl)
  )

  # Every row has non-empty primary-source provenance and PDF checksum.
  prov_cols <- c(
    "unit",
    "status",
    "source",
    "source_table",
    "source_page",
    "source_row",
    "source_pdf_md5"
  )
  for (col in prov_cols) {
    testthat::expect_false(anyNA(tbl[[col]]), info = col)
    testthat::expect_true(all(nzchar(trimws(tbl[[col]]))), info = col)
  }

  # All non-missing numeric values are strictly positive and finite.
  present <- tbl |> dplyr::filter(!is.na(.data$value))
  testthat::expect_true(all(is.finite(present$value) & present$value > 0))

  # Exact Equation 10.30 closure for IPCC 2019 (0.23 * 120 / 1000 * 365).
  c19 <- whep::get_reindeer_ipcc_coefs(edition = "ipcc_2019")
  vals19 <- stats::setNames(c19$value, c19$parameter)
  testthat::expect_equal(vals19[["tam_kg"]], 120)
  testthat::expect_equal(vals19[["n_rate"]], 0.23)
  testthat::expect_equal(vals19[["nex_kg_n_head_yr"]], 10.074)
  testthat::expect_lt(
    abs(
      vals19[["nex_kg_n_head_yr"]] -
        vals19[["n_rate"]] * vals19[["tam_kg"]] / 1000 * 365
    ),
    1e-6
  )
  testthat::expect_true(is.na(vals19[["enteric_ch4_ef"]]))
  testthat::expect_equal(vals19[["manure_ch4_ef"]], 0.36)
  testthat::expect_equal(vals19[["vs_excretion_daily"]], 0.39)
  testthat::expect_equal(vals19[["methane_potential"]], 0.19)
  testthat::expect_true(is.na(vals19[["manure_mcf"]]))
  testthat::expect_equal(vals19[["awms_prp_fraction"]], 1)
  testthat::expect_equal(vals19[["ef3_prp"]], 0.003)

  # Truthful NAs and verified values for IPCC 2006.
  c06 <- whep::get_reindeer_ipcc_coefs(edition = "ipcc_2006")
  vals06 <- stats::setNames(c06$value, c06$parameter)
  testthat::expect_true(is.na(vals06[["tam_kg"]]))
  testthat::expect_true(is.na(vals06[["n_rate"]]))
  testthat::expect_true(is.na(vals06[["nex_kg_n_head_yr"]]))
  testthat::expect_true(is.na(vals06[["enteric_ch4_ef"]]))
  testthat::expect_equal(vals06[["manure_ch4_ef"]], 0.36)
  testthat::expect_equal(vals06[["vs_excretion_daily"]], 0.39)
  testthat::expect_equal(vals06[["methane_potential"]], 0.19)
  testthat::expect_equal(vals06[["manure_mcf"]], 0.02)
  testthat::expect_true(is.na(vals06[["awms_prp_fraction"]]))
  testthat::expect_equal(vals06[["ef3_prp"]], 0.01)

  # Equation 10.23 manure CH4 cross-check for IPCC 2006 Table 10A-9.
  eq_10_23 <- vals06[["vs_excretion_daily"]] *
    365 *
    vals06[["methane_potential"]] *
    0.67 *
    vals06[["manure_mcf"]]
  testthat::expect_equal(round(eq_10_23, 2), vals06[["manure_ch4_ef"]])

  # Policy 18: live animals_codes and items_full stay unchanged.
  testthat::expect_false(any(stringr::str_detect(
    whep::animals_codes$item_cbs,
    "(?i)reindeer"
  )))
  testthat::expect_false(any(
    stringr::str_detect(whep::items_full$item_cbs, "(?i)reindeer"),
    na.rm = TRUE
  ))
})

testthat::test_that("whep_coef_table loads reindeer_ipcc_coefs with typed NAs", {
  raw_tbl <- whep::whep_coef_table("reindeer_ipcc_coefs")
  acc_tbl <- whep::get_reindeer_ipcc_coefs()

  testthat::expect_equal(nrow(raw_tbl), nrow(acc_tbl))
  testthat::expect_true(is.numeric(raw_tbl$value))
  testthat::expect_identical(is.na(raw_tbl$value), is.na(acc_tbl$value))
  testthat::expect_equal(raw_tbl$value, acc_tbl$value)
})

testthat::test_that("get_reindeer_ipcc_coefs filters and validates arguments", {
  c19_present <- whep::get_reindeer_ipcc_coefs(
    edition = "ipcc_2019",
    include_missing = FALSE
  )
  testthat::expect_equal(nrow(c19_present), 8L)
  testthat::expect_false(anyNA(c19_present$value))

  c06_present <- whep::get_reindeer_ipcc_coefs(
    edition = "ipcc_2006",
    include_missing = FALSE
  )
  testthat::expect_equal(nrow(c06_present), 5L)
  testthat::expect_false(anyNA(c06_present$value))

  testthat::expect_error(
    whep::get_reindeer_ipcc_coefs(edition = "ipcc_1996"),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::get_reindeer_ipcc_coefs(edition = character()),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::get_reindeer_ipcc_coefs(edition = NA_character_),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::get_reindeer_ipcc_coefs(include_missing = NA),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::get_reindeer_ipcc_coefs(include_missing = "yes"),
    class = "whep_error_invalid_argument"
  )
})

testthat::test_that("reindeer IPCC validator catches Equation 10.30 and schema errors", {
  base_tbl <- whep::get_reindeer_ipcc_coefs()

  bad_nex <- base_tbl |>
    dplyr::mutate(
      value = dplyr::if_else(
        .data$edition == "ipcc_2019" & .data$parameter == "nex_kg_n_head_yr",
        5.75,
        .data$value
      )
    )
  testthat::expect_error(
    whep:::.validate_reindeer_ipcc_tbl(bad_nex),
    class = "whep_error_reindeer_coef_closure"
  )

  orphan_nex <- base_tbl |>
    dplyr::mutate(
      status = dplyr::if_else(
        .data$edition == "ipcc_2006" & .data$parameter == "nex_kg_n_head_yr",
        "derived_eq_10_30",
        .data$status
      ),
      value = dplyr::if_else(
        .data$edition == "ipcc_2006" & .data$parameter == "nex_kg_n_head_yr",
        5.75,
        .data$value
      )
    )
  testthat::expect_error(
    whep:::.validate_reindeer_ipcc_tbl(orphan_nex),
    class = "whep_error_reindeer_coef_closure"
  )

  blank_page <- base_tbl
  blank_page$source_page[1] <- ""
  testthat::expect_error(
    whep:::.validate_reindeer_ipcc_tbl(blank_page),
    class = "whep_error_reindeer_coef_schema"
  )

  non_pos <- base_tbl
  non_pos$value[1] <- 0
  testthat::expect_error(
    whep:::.validate_reindeer_ipcc_tbl(non_pos),
    class = "whep_error_reindeer_coef_schema"
  )

  dup_key <- dplyr::bind_rows(base_tbl, base_tbl[1, ])
  testthat::expect_error(
    whep:::.validate_reindeer_ipcc_tbl(dup_key),
    class = "whep_error_reindeer_coef_schema"
  )
})

testthat::test_that("check_reindeer_item1171_overlap enforces count_date", {
  fao_empty <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    value = double()
  )

  # Missing count_date column aborts cleanly (even with zero rows).
  no_date_col <- tibble::tribble(
    ~polity_code,    ~year, ~heads,
    "NOR-1905-2025", 2020L, 210000
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(no_date_col, fao_empty),
    class = "whep_error_missing_column"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(no_date_col[0, ], fao_empty),
    class = "whep_error_missing_column"
  )

  # Missing count_date value on observed row aborts cleanly.
  na_date_observed <- tibble::tribble(
    ~polity_code,    ~year, ~heads, ~count_date,
    "NOR-1905-2025", 2020L, 210000, NA_character_
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(na_date_observed, fao_empty),
    class = "whep_error_invalid_count_date"
  )

  # Invalid count_date label aborts cleanly.
  bad_date_label <- tibble::tribble(
    ~polity_code,    ~year, ~heads, ~count_date,
    "NOR-1905-2025", 2020L, 210000, "summer"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(bad_date_label, fao_empty),
    class = "whep_error_invalid_count_date"
  )

  # Both winter and pre_slaughter accepted for the same polity-year.
  both_seasons <- tibble::tribble(
    ~polity_code,    ~year, ~heads, ~count_date,
    "NOR-1905-2025", 2020L, 210000, "winter",
    "NOR-1905-2025", 2020L, 265000, "pre_slaughter"
  )
  res <- testthat::expect_no_warning(
    whep::check_reindeer_item1171_overlap(both_seasons, fao_empty)
  )
  testthat::expect_equal(nrow(res), 2L)
  testthat::expect_equal(res$count_date, c("winter", "pre_slaughter"))
})

testthat::test_that("check_reindeer_item1171_overlap flags head overlaps and warns", {
  herds <- tibble::tribble(
    ~polity_code,    ~year, ~heads,  ~count_date,     ~source,
    "NOR-1905-2025", 2020L, 210000,  "winter",        "SSB Norway",
    "SWE-1905-2025", 2020L, 240000,  "winter",        "Sami Parliament",
    "FIN-1944-2025", 2020L, 190000,  "pre_slaughter", "Luke Finland",
    "RUS-1991-2025", 2020L, 1600000, "winter",        "Rosstat",
    "GRL-1953-2025", 2020L, NA_real_, NA_character_,  NA_character_
  )
  fao_1171 <- tibble::tribble(
    ~polity_code,    ~year, ~item_code, ~element,       ~unit,       ~value,
    "NOR-1905-2025", 2020L, 1171L,      "Stocks",       "1000 Head",  50,
    "SWE-1905-2025", 2020L, 1171L,      "Import value", "1000 USD",  152,
    "SWE-1905-2025", 2020L, 1171L,      "Import qty",   "An",          0,
    "FIN-1944-2025", 2020L, 866L,       "Stocks",       "An",      850000,
    "RUS-1991-2025", 2020L, 1171L,      "Stocks",       "An",      80000
  )

  testthat::expect_warning(
    res <- whep::check_reindeer_item1171_overlap(herds, fao_1171),
    class = "whep_warning_reindeer_item1171_overlap"
  )

  testthat::expect_equal(nrow(res), 5L)
  testthat::expect_equal(res$overlap_flag, c(TRUE, FALSE, FALSE, TRUE, FALSE))
  testthat::expect_equal(
    res$faostat_1171_heads,
    c(50000, 0, 0, 80000, 0)
  )
  testthat::expect_equal(
    res$overlap_ratio,
    c(50000 / 210000, NA_real_, NA_real_, 80000 / 1600000, NA_real_)
  )
  testthat::expect_equal(
    res$overlap_status,
    c(
      "overlap_heads",
      "value_only_1171",
      "no_overlap",
      "overlap_heads",
      "missing_reindeer_count"
    )
  )
  testthat::expect_equal(res$source[1], "SSB Norway")
  testthat::expect_true(res$faostat_1171_value_only[2])
  testthat::expect_false(res$faostat_1171_value_only[1])

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(
      res,
      columns = c(
        "polity_code",
        "year",
        "count_date",
        "heads",
        "faostat_1171_heads",
        "overlap_flag",
        "overlap_status"
      )
    )
    pointblank::expect_col_vals_not_null(res, columns = "overlap_flag")
    pointblank::expect_col_vals_in_set(
      res,
      columns = "overlap_status",
      set = c(
        "overlap_heads",
        "value_only_1171",
        "no_overlap",
        "zero_reindeer_count",
        "missing_reindeer_count"
      )
    )
  }
})

testthat::test_that("check_reindeer_item1171_overlap stays silent without 1171 heads", {
  herds <- tibble::tribble(
    ~polity_code,    ~year, ~heads, ~count_date,
    "NOR-1905-2025", 2020L, 210000, "winter",
    "FIN-1944-2025", 2020L, 0,      "winter"
  )

  # Absent 1171 rows.
  empty_1171 <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    value = double()
  )
  res_empty <- testthat::expect_no_warning(
    whep::check_reindeer_item1171_overlap(herds, empty_1171)
  )
  testthat::expect_equal(res_empty$overlap_flag, c(FALSE, FALSE))
  testthat::expect_equal(
    res_empty$overlap_status,
    c("no_overlap", "zero_reindeer_count")
  )

  # Zero head counts and monetary value only (matches real FAOSTAT Trade).
  zero_and_usd <- tibble::tribble(
    ~polity_code,    ~year, ~element,        ~unit,      ~value,
    "NOR-1905-2025", 2020L, "Import value",  "1000 USD", 120,
    "NOR-1905-2025", 2020L, "Import qty",    "An",       0,
    "FIN-1944-2025", 2020L, "Stocks",        "An",       0
  )
  res_usd <- testthat::expect_no_warning(
    whep::check_reindeer_item1171_overlap(herds, zero_and_usd)
  )
  testthat::expect_equal(res_usd$overlap_flag, c(FALSE, FALSE))
  testthat::expect_equal(
    res_usd$overlap_status,
    c("value_only_1171", "zero_reindeer_count")
  )
})

testthat::test_that("check_reindeer_item1171_overlap handles empty and bad inputs", {
  empty_herds <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    heads = double(),
    count_date = character()
  )
  empty_1171 <- tibble::tibble(
    polity_code = character(),
    year = integer(),
    value = double()
  )

  res_empty <- testthat::expect_no_warning(
    whep::check_reindeer_item1171_overlap(empty_herds, empty_1171)
  )
  testthat::expect_equal(nrow(res_empty), 0L)
  testthat::expect_equal(ncol(res_empty), 12L)

  dup_herds <- tibble::tribble(
    ~polity_code,    ~year, ~heads, ~count_date,
    "NOR-1905-2025", 2020L, 210000, "winter",
    "NOR-1905-2025", 2020L, 215000, "winter"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(dup_herds, empty_1171),
    class = "whep_error_duplicate_keys"
  )

  neg_herds <- tibble::tribble(
    ~polity_code,    ~year, ~heads, ~count_date,
    "NOR-1905-2025", 2020L, -10,    "winter"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(neg_herds, empty_1171),
    class = "whep_error_invalid_argument"
  )

  neg_1171 <- tibble::tribble(
    ~polity_code,    ~year, ~value,
    "NOR-1905-2025", 2020L, -5
  )
  valid_herds <- tibble::tribble(
    ~polity_code,    ~year, ~heads, ~count_date,
    "NOR-1905-2025", 2020L, 210000, "winter"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(valid_herds, neg_1171),
    class = "whep_error_invalid_argument"
  )

  bad_1171_cols <- tibble::tibble(polity_code = "NOR-1905-2025", year = 2020L)
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(valid_herds, bad_1171_cols),
    class = "whep_error_missing_column"
  )
})

testthat::test_that("check_reindeer_item1171_overlap collapses 4+ positive labels, preserves restricted provenance, and leaks no selfref", {
  herds <- tibble::tribble(
    ~polity_code,    ~year, ~heads, ~count_date,
    "NOR-1905-2025", 2020L, 210000, "winter"
  )
  fao <- tibble::tribble(
    ~polity_code,    ~year, ~item_code, ~element,  ~unit,       ~value,
    "NOR-1905-2025", 2020L, 1171L,      "El_D",    "Head",      10,
    "NOR-1905-2025", 2020L, 1171L,      "El_B",    "1000 Head", 2,
    "NOR-1905-2025", 2020L, 1171L,      "El_C",    "An",        5,
    "NOR-1905-2025", 2020L, 1171L,      "El_A",    "1000 USD",  50,
    "NOR-1905-2025", 2020L, 1171L,      "El_Zero", "Head",      0
  )
  fao_r <- fao
  fao_r$data_access <- "restricted"
  fao_r <- whep::whep_carry_access(fao_r)
  fao_r$data_access <- NULL

  res <- NULL
  testthat::expect_warning(
    res <- whep::check_reindeer_item1171_overlap(herds, fao_r),
    class = "whep_warning_reindeer_item1171_overlap"
  )
  testthat::expect_equal(res$faostat_1171_heads, 2015, tolerance = 1e-12)
  testthat::expect_identical(
    res$faostat_1171_elements,
    "El_A; El_B; El_C; El_D"
  )
  testthat::expect_identical(
    res$faostat_1171_units,
    "1000 Head; 1000 USD; An; Head"
  )
  testthat::expect_identical(whep::whep_data_access(res), "restricted")
  testthat::expect_null(attr(res, ".internal.selfref"))
})
