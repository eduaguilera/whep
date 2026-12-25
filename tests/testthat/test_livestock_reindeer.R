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

testthat::test_that("get_reindeer_ipcc_coefs enforces invariants, scaling, and mocked-reader validation", {
  all_c <- whep::get_reindeer_ipcc_coefs()
  both_c <- whep::get_reindeer_ipcc_coefs(edition = c("ipcc_2019", "ipcc_2006"))
  testthat::expect_identical(both_c, all_c)

  # Duplicate edition argument is idempotent (no duplicated rows).
  dup_ed <- whep::get_reindeer_ipcc_coefs(edition = c("ipcc_2019", "ipcc_2019"))
  one_ed <- whep::get_reindeer_ipcc_coefs(edition = "ipcc_2019")
  testthat::expect_identical(dup_ed, one_ed)

  # Partition & status-value biconditional invariant across editions.
  for (ed in c("ipcc_2019", "ipcc_2006")) {
    full_ed <- whep::get_reindeer_ipcc_coefs(
      edition = ed,
      include_missing = TRUE
    )
    pres_ed <- whep::get_reindeer_ipcc_coefs(
      edition = ed,
      include_missing = FALSE
    )
    testthat::expect_equal(
      nrow(full_ed),
      nrow(pres_ed) + sum(is.na(full_ed$value))
    )
    is_pres_status <- full_ed$status %in% c("verified", "derived_eq_10_30")
    testthat::expect_identical(!is.na(full_ed$value), is_pres_status)
  }

  # Herd-scaling conservation invariants for IPCC 2019 N excretion and PRP N2O.
  v19 <- stats::setNames(one_ed$value, one_ed$parameter)
  herds_n <- c(1, 500, 210000)
  n_direct <- herds_n * v19[["nex_kg_n_head_yr"]]
  n_eq1030 <- herds_n * v19[["n_rate"]] * v19[["tam_kg"]] / 1000 * 365
  testthat::expect_equal(n_direct, n_eq1030, tolerance = 1e-12)
  prp_n2o <- n_direct * v19[["awms_prp_fraction"]] * v19[["ef3_prp"]]
  testthat::expect_equal(
    prp_n2o / herds_n,
    rep(v19[["nex_kg_n_head_yr"]] * v19[["ef3_prp"]], length(herds_n)),
    tolerance = 1e-12
  )

  # Extra argument validation branches.
  testthat::expect_error(
    whep::get_reindeer_ipcc_coefs(edition = 2019),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::get_reindeer_ipcc_coefs(include_missing = c(TRUE, FALSE)),
    class = "whep_error_invalid_argument"
  )

  # Mocked reader verifies get_reindeer_ipcc_coefs() enforces table validation.
  bad_tbl <- all_c |>
    dplyr::mutate(
      value = dplyr::if_else(
        .data$edition == "ipcc_2019" & .data$parameter == "nex_kg_n_head_yr",
        999,
        .data$value
      )
    )
  testthat::local_mocked_bindings(
    .read_reindeer_ipcc_coefs = function() bad_tbl,
    .package = "whep"
  )
  testthat::expect_error(
    whep::get_reindeer_ipcc_coefs(),
    class = "whep_error_reindeer_coef_closure"
  )
})

testthat::test_that(".validate_reindeer_ipcc_tbl catches all remaining schema and value defects", {
  base_tbl <- whep::get_reindeer_ipcc_coefs()

  # Missing required column.
  testthat::expect_error(
    whep:::.validate_reindeer_ipcc_tbl(dplyr::select(base_tbl, -"notes")),
    class = "whep_error_reindeer_coef_schema"
  )

  # Invalid status string.
  bad_stat <- base_tbl
  bad_stat$status[1L] <- "guessed"
  testthat::expect_error(
    whep:::.validate_reindeer_ipcc_tbl(bad_stat),
    class = "whep_error_reindeer_coef_schema"
  )

  # Verified row with NA, negative, Inf, or NaN value.
  for (bad_v in list(NA_real_, -1, Inf, NaN)) {
    mut <- base_tbl
    mut$value[1L] <- bad_v
    testthat::expect_error(
      whep:::.validate_reindeer_ipcc_tbl(mut),
      class = "whep_error_reindeer_coef_schema"
    )
  }

  # Absent/not_reported row carrying a numeric value.
  abs_idx <- which(base_tbl$status == "absent_in_source")[1L]
  bad_abs <- base_tbl
  bad_abs$value[abs_idx] <- 20
  testthat::expect_error(
    whep:::.validate_reindeer_ipcc_tbl(bad_abs),
    class = "whep_error_reindeer_coef_schema"
  )

  # Edition missing one of n_rate / tam_kg / nex_kg_n_head_yr.
  drop_tam <- base_tbl[
    !(base_tbl$edition == "ipcc_2019" & base_tbl$parameter == "tam_kg"),
  ]
  testthat::expect_error(
    whep:::.validate_reindeer_ipcc_tbl(drop_tam),
    class = "whep_error_reindeer_coef_schema"
  )

  # NA notes and 0-row valid schema are accepted cleanly.
  na_notes <- base_tbl
  na_notes$notes <- NA_character_
  testthat::expect_identical(
    nrow(whep:::.validate_reindeer_ipcc_tbl(na_notes)),
    nrow(base_tbl)
  )
  testthat::expect_equal(
    nrow(whep:::.validate_reindeer_ipcc_tbl(base_tbl[0L, ])),
    0L
  )
})

testthat::test_that("check_reindeer_item1171_overlap preserves scaling, units, seasons, and label-collapse invariants", {
  # All 5 head units (with case/whitespace variants) + unit-less NA scale accurately.
  herds <- tibble::tribble(
    ~polity_code,    ~year, ~heads, ~count_date,
    "NOR-1905-2025", 1960L, 100000, "winter",
    "NOR-1905-2025", 1960L, 200000, "pre_slaughter",
    "SWE-1905-2025", 1850L,  50000, "winter",
    "FIN-1944-2025", 2020L,  80000, "winter",
    "RUS-1991-2025", 2020L,  40000, "winter"
  )
  fao <- tibble::tribble(
    ~polity_code,    ~year, ~item_code, ~element, ~unit,         ~value,
    # NOR: 5 distinct units -> 2 + 3000 + 4000 + 5 + 6 + 7 = 7020 heads + 50 USD
    "NOR-1905-2025", 1960L, 1171L,      "E1",     "An",          2,
    "NOR-1905-2025", 1960L, 1171L,      "E2",     " 1000 HEAD ", 3,
    "NOR-1905-2025", 1960L, 1171L,      "E3",     "1000 an",     4,
    "NOR-1905-2025", 1960L, 1171L,      "E4",     " Head ",      5,
    "NOR-1905-2025", 1960L, 1171L,      "E5",     "NO",          6,
    "NOR-1905-2025", 1960L, 1171L,      "E5",     NA_character_, 7,
    "NOR-1905-2025", 1960L, 1171L,      "E6",     "1000 USD",    50,
    # SWE: 2 distinct positive labels (g2 branch) + duplicate label
    "SWE-1905-2025", 1850L, 1171L,      "B_el",   "An",          100,
    "SWE-1905-2025", 1850L, 1171L,      "A_el",   "Head",        200,
    "SWE-1905-2025", 1850L, 1171L,      "A_el",   "Head",        300,
    # FIN: 3 distinct positive labels (g3 branch)
    "FIN-1944-2025", 2020L, 1171L,      "C_el",   "An",          10,
    "FIN-1944-2025", 2020L, 1171L,      "A_el",   "Head",        20,
    "FIN-1944-2025", 2020L, 1171L,      "B_el",   "No",          30,
    # RUS: 1 positive label (g1 branch) + extra unmatched polity ignored
    "RUS-1991-2025", 2020L, 1171L,      "Only",   "An",          400,
    "ISL-1944-2025", 2020L, 1171L,      "Extra",  "An",          9999
  )

  res <- NULL
  testthat::expect_warning(
    res <- whep::check_reindeer_item1171_overlap(herds, fao),
    class = "whep_warning_reindeer_item1171_overlap"
  )

  # Output preserves exact row count and row order of reindeer_stocks.
  testthat::expect_equal(nrow(res), nrow(herds))
  testthat::expect_identical(res$polity_code, herds$polity_code)
  testthat::expect_identical(res$count_date, herds$count_date)
  testthat::expect_equal(
    res$faostat_1171_heads,
    c(7020, 7020, 600, 60, 400),
    tolerance = 1e-12
  )
  # Mixed heads + USD in NOR is overlap_heads (NOT value_only_1171).
  testthat::expect_false(res$faostat_1171_value_only[1L])
  testthat::expect_identical(res$overlap_status[1L], "overlap_heads")

  # Two seasons for same polity-year share faostat_1171_heads; ratio scales inversely.
  testthat::expect_equal(
    res$overlap_ratio[1L] / res$overlap_ratio[2L],
    herds$heads[2L] / herds$heads[1L],
    tolerance = 1e-12
  )

  # Collapsed label branches g1 (RUS), g2 (SWE), g3 (FIN), gm (NOR).
  testthat::expect_identical(res$faostat_1171_elements[5L], "Only")
  testthat::expect_identical(res$faostat_1171_elements[3L], "A_el; B_el")
  testthat::expect_identical(res$faostat_1171_elements[4L], "A_el; B_el; C_el")
  testthat::expect_identical(
    res$faostat_1171_elements[1L],
    "E1; E2; E3; E4; E5; E6"
  )

  # Scale invariance of overlap_ratio when both herds and fao scale by k.
  k <- 2.5
  res_k <- suppressWarnings(whep::check_reindeer_item1171_overlap(
    dplyr::mutate(herds, heads = .data$heads * k),
    dplyr::mutate(fao, value = .data$value * k)
  ))
  testthat::expect_equal(
    res_k$overlap_ratio,
    res$overlap_ratio,
    tolerance = 1e-12
  )

  # Scaling fao alone scales overlap_ratio linearly by k.
  res_fao_k <- suppressWarnings(whep::check_reindeer_item1171_overlap(
    herds,
    dplyr::mutate(fao, value = .data$value * k)
  ))
  testthat::expect_equal(
    res_fao_k$overlap_ratio,
    res$overlap_ratio * k,
    tolerance = 1e-12
  )
})

testthat::test_that("check_reindeer_item1171_overlap handles zero/NA herds with 1171 heads, DT inputs, restricted 0-row, and type guards", {
  # Zero and NA reindeer heads stay silent even when faostat_1171 has positive heads.
  herds_z <- tibble::tribble(
    ~polity_code,    ~year, ~heads,   ~count_date,
    "NOR-1905-2025", 2020,  0,        "winter",
    "SWE-1905-2025", 2020,  NA_real_, "winter",
    "FIN-1944-2025", 2020,  NA_real_, NA_character_
  )
  fao_min <- tibble::tribble(
    ~polity_code,    ~year, ~value,
    "NOR-1905-2025", 2020L, 5000,
    "SWE-1905-2025", 2020L, 3000,
    "FIN-1944-2025", 2020L, 1000
  )
  res_z <- testthat::expect_no_warning(
    whep::check_reindeer_item1171_overlap(herds_z, fao_min)
  )
  testthat::expect_identical(res_z$overlap_flag, c(FALSE, FALSE, FALSE))
  testthat::expect_true(all(is.na(res_z$overlap_ratio)))
  testthat::expect_equal(res_z$faostat_1171_heads, c(5000, 3000, 1000))
  testthat::expect_identical(
    res_z$overlap_status,
    c("zero_reindeer_count", "missing_reindeer_count", "missing_reindeer_count")
  )
  testthat::expect_true(all(is.na(res_z$faostat_1171_elements)))
  testthat::expect_true(all(is.na(res_z$faostat_1171_units)))

  # Only non-1171 item_code rows in faostat_1171 -> empty agg, silent no_overlap.
  herds_one <- tibble::tribble(
    ~polity_code,    ~year, ~heads, ~count_date,
    "NOR-1905-2025", 2020L, 210000, "winter"
  )
  fao_other <- tibble::tribble(
    ~polity_code,    ~year, ~item_code, ~value,
    "NOR-1905-2025", 2020L, 866L,       90000
  )
  res_other <- testthat::expect_no_warning(
    whep::check_reindeer_item1171_overlap(herds_one, fao_other)
  )
  testthat::expect_equal(res_other$faostat_1171_heads, 0)
  testthat::expect_identical(res_other$overlap_status, "no_overlap")

  # data.table inputs remain immutable and emit clean tibbles without selfref.
  h_dt <- data.table::as.data.table(herds_one)
  f_dt <- data.table::as.data.table(fao_min)
  h_orig <- data.table::copy(h_dt)
  f_orig <- data.table::copy(f_dt)
  res_dt <- suppressWarnings(whep::check_reindeer_item1171_overlap(h_dt, f_dt))
  testthat::expect_s3_class(res_dt, "tbl_df")
  testthat::expect_null(attr(res_dt, ".internal.selfref"))
  testthat::expect_identical(h_dt, h_orig)
  testthat::expect_identical(f_dt, f_orig)

  # Restricted provenance preserved from reindeer_stocks AND on 0-row outputs.
  mk_r <- function(df) {
    d <- df
    d$data_access <- "restricted"
    d <- whep::whep_carry_access(d)
    d$data_access <- NULL
    d
  }
  res_r_h <- testthat::expect_no_warning(
    whep::check_reindeer_item1171_overlap(mk_r(herds_one), fao_other)
  )
  testthat::expect_identical(whep::whep_data_access(res_r_h), "restricted")

  res_r_0a <- testthat::expect_no_warning(
    whep::check_reindeer_item1171_overlap(mk_r(herds_one)[0L, ], fao_min)
  )
  res_r_0b <- testthat::expect_no_warning(
    whep::check_reindeer_item1171_overlap(herds_one[0L, ], mk_r(fao_min))
  )
  testthat::expect_identical(whep::whep_data_access(res_r_0a), "restricted")
  testthat::expect_identical(whep::whep_data_access(res_r_0b), "restricted")

  # Exhaustive validation error branches.
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(list(), fao_min),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(herds_one, list()),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(
      dplyr::mutate(herds_one, polity_code = 1L),
      fao_min
    ),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(
      dplyr::mutate(herds_one, year = "2020"),
      fao_min
    ),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(
      dplyr::mutate(herds_one, heads = "210000"),
      fao_min
    ),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(
      dplyr::mutate(herds_one, count_date = factor("winter")),
      fao_min
    ),
    class = "whep_error_invalid_count_date"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(
      dplyr::mutate(herds_one, polity_code = "   "),
      fao_min
    ),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(
      dplyr::mutate(herds_one, year = NA_integer_),
      fao_min
    ),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(
      dplyr::mutate(herds_one, heads = Inf),
      fao_min
    ),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(
      dplyr::mutate(herds_one, heads = 0, count_date = NA_character_),
      fao_min
    ),
    class = "whep_error_invalid_count_date"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(
      dplyr::mutate(herds_one, heads = NA_real_, count_date = ""),
      fao_min
    ),
    class = "whep_error_invalid_count_date"
  )
  dup_na_h <- tibble::tribble(
    ~polity_code,    ~year, ~heads,   ~count_date,
    "NOR-1905-2025", 2020L, NA_real_, NA_character_,
    "NOR-1905-2025", 2020L, NA_real_, NA_character_
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(dup_na_h, fao_min),
    class = "whep_error_duplicate_keys"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(
      herds_one,
      dplyr::mutate(fao_min, polity_code = 1L)
    ),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(
      herds_one,
      dplyr::mutate(fao_min, year = "2020")
    ),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(
      herds_one,
      dplyr::mutate(fao_min, value = "100")
    ),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(
      herds_one,
      dplyr::mutate(fao_min, value = Inf)
    ),
    class = "whep_error_invalid_argument"
  )
})

testthat::test_that("check_reindeer_item1171_overlap rejects NaN, fractional/overflow years, bad 1171 keys, and normalizes blank units", {
  herds_ok <- tibble::tribble(
    ~polity_code,    ~year, ~heads, ~count_date,
    "NOR-1905-2025", 2020L, 210000, "winter"
  )
  fao_ok <- tibble::tribble(
    ~polity_code,    ~year, ~item_code, ~unit, ~value,
    "NOR-1905-2025", 2020L, 1171L,      "An",  500
  )

  # Bug 8: NaN in heads or faostat_1171$value must abort (not silently pass as NA).
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(
      dplyr::mutate(herds_ok, heads = NaN),
      fao_ok
    ),
    class = "whep_error_invalid_argument"
  )
  testthat::expect_error(
    whep::check_reindeer_item1171_overlap(
      herds_ok,
      dplyr::mutate(fao_ok, value = NaN)
    ),
    class = "whep_error_invalid_argument"
  )

  # Bug 9: fractional, non-finite, and overflow years abort cleanly without base warnings.
  for (bad_yr in list(2020.5, Inf, -Inf, NaN, 1e12, NA_real_)) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::check_reindeer_item1171_overlap(
          dplyr::mutate(herds_ok, year = bad_yr),
          fao_ok
        ),
        class = "whep_error_invalid_argument"
      )
    )
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::check_reindeer_item1171_overlap(
          herds_ok,
          dplyr::mutate(fao_ok, year = bad_yr)
        ),
        class = "whep_error_invalid_argument"
      )
    )
  }

  # Bug 9: faostat_1171 polity_code and item_code validated cleanly without warnings.
  for (bad_pol in list(NA_character_, "", "   ")) {
    testthat::expect_error(
      whep::check_reindeer_item1171_overlap(
        herds_ok,
        dplyr::mutate(fao_ok, polity_code = bad_pol)
      ),
      class = "whep_error_invalid_argument"
    )
  }
  for (bad_ic in list(1171.5, Inf, -Inf, NaN, 1e12, "1171", "abc", TRUE)) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::check_reindeer_item1171_overlap(
          herds_ok,
          dplyr::mutate(fao_ok, item_code = bad_ic)
        ),
        class = "whep_error_invalid_argument"
      )
    )
  }

  # Valid NA_integer_ item_code still filtered out cleanly without overlap.
  res_na_ic <- testthat::expect_no_warning(
    whep::check_reindeer_item1171_overlap(
      herds_ok,
      dplyr::mutate(fao_ok, item_code = NA_integer_)
    )
  )
  testthat::expect_equal(res_na_ic$faostat_1171_heads, 0)
  testthat::expect_identical(res_na_ic$overlap_status, "no_overlap")

  # Bug 10: blank "" and whitespace "   " units count as head counts like NA unit.
  fao_blank <- tibble::tribble(
    ~polity_code,    ~year, ~item_code, ~element, ~unit, ~value,
    "NOR-1905-2025", 2020L, 1171L,      "Stocks", "",    300,
    "NOR-1905-2025", 2020L, 1171L,      "Stocks", "   ", 200
  )
  res_blank <- NULL
  testthat::expect_warning(
    res_blank <- whep::check_reindeer_item1171_overlap(herds_ok, fao_blank),
    class = "whep_warning_reindeer_item1171_overlap"
  )
  testthat::expect_equal(res_blank$faostat_1171_heads, 500, tolerance = 1e-12)
  testthat::expect_false(res_blank$faostat_1171_value_only)
  testthat::expect_true(res_blank$overlap_flag)
  testthat::expect_identical(res_blank$overlap_status, "overlap_heads")
  testthat::expect_true(is.na(res_blank$faostat_1171_units))
})
