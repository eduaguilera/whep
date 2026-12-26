# Boundary-2 FABIO region projection and permanent unfold invariant
# (Policies 2 & 3, whep#1674, whep#680).

test_that("polity_area_crosswalk is permanently unfolded for every area", {
  cw <- whep::polity_area_crosswalk
  folded <- cw[!is.na(cw$area_code) & cw$area_code != cw$polity_area_code, ]
  expect_equal(nrow(folded), 0L)
  expect_false(any(
    cw$mapping_source %in%
      c("fabio_row_fold", "fabio_row_promoted", "whep_bucket_aggregate")
  ))
  expect_false("F206-2011-2025" %in% cw$polity_code)
})

test_that(".project_to_fabio_regions maps RoW, Sudan, Ethiopia, and own polities", {
  input <- tibble::tribble(
    ~polity_code,     ~year, ~polity_area_code, ~value,
    "SYR-1967-2025",  2015L,              212L,     10,
    "MKD-1991-2025",  2015L,              154L,      5,
    "SWZ-1894-2025",  2015L,              209L,      3,
    "NCL-1800-2025",  2015L,              153L,      2,
    "ROW-1850-2025",  2015L,              999L,      1,
    "SDN-2011-2025",  2015L,              276L,     40,
    "SSD-2011-2025",  2015L,              277L,     15,
    "SUD-1956-2011",  2005L,              206L,     50,
    "F206-2011-2025", 2015L,              206L,      4,
    "ETH-1952-1993",  1990L,               62L,     25,
    "ETH-1993-2025",  2015L,              238L,     30,
    "ESP-1800-2025",  2015L,              203L,    100,
    "USA-1959-2025",  2015L,              231L,    200,
    "UNKNOWN-1900",   2015L,               NA,       7
  )

  annotated <- expect_no_warning(whep:::.project_to_fabio_regions(input))
  expect_equal(nrow(annotated), nrow(input))
  expect_equal(
    annotated$polity_area_code,
    c(
      999L,
      999L,
      999L,
      999L,
      999L,
      206L,
      206L,
      206L,
      206L,
      238L,
      238L,
      203L,
      231L,
      NA_integer_
    )
  )
  expect_equal(sum(annotated$value), sum(input$value))

  # Every FABIO RoW member polity in the shipped crosswalk maps to 999L.
  cw <- tibble::as_tibble(whep::polity_area_crosswalk)
  row_polities <- unique(stats::na.omit(cw$polity_code[
    cw$fabio_code %in% 999L
  ]))
  row_tbl <- tibble::tibble(polity_code = row_polities, year = 2015L)
  projected_row <- whep:::.project_to_fabio_regions(row_tbl)
  expect_true(all(projected_row$polity_area_code == 999L))
})

test_that(".project_to_fabio_regions sums value_cols with exact conservation", {
  df <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs_code, ~production, ~area_harvested,
    "SYR-1967-2025", 2015L,          2511L,       100.5,            50.0,
    "MKD-1991-2025", 2015L,          2511L,        25.5,            10.0,
    "ROW-1850-2025", 2015L,          2511L,         4.0,             2.0,
    "SDN-2011-2025", 2015L,          2511L,        80.0,            40.0,
    "SSD-2011-2025", 2015L,          2511L,        20.0,            15.0,
    "ESP-1800-2025", 2015L,          2511L,       500.0,           200.0,
    "ESP-1800-2025", 2016L,          2511L,       520.0,           205.0,
    "ESP-1800-2025", 2016L,          2513L,       300.0,           120.0,
    "UNKNOWN-1900",  2015L,          2511L,        12.0,            NA,
    "GRL-1800-2025", 2016L,          2511L,        NA,              NA
  )

  out <- whep:::.project_to_fabio_regions(
    df,
    value_cols = c("production", "area_harvested")
  )

  expect_equal(
    sum(out$production, na.rm = TRUE),
    sum(df$production, na.rm = TRUE)
  )
  expect_equal(
    sum(out$area_harvested, na.rm = TRUE),
    sum(df$area_harvested, na.rm = TRUE)
  )

  row_2015 <- out[out$polity_area_code %in% 999L & out$year == 2015L, ]
  expect_equal(row_2015$production, 130.0)
  expect_equal(row_2015$area_harvested, 62.0)

  sudan_2015 <- out[out$polity_area_code %in% 206L & out$year == 2015L, ]
  expect_equal(sudan_2015$production, 100.0)
  expect_equal(sudan_2015$area_harvested, 55.0)

  row_2016 <- out[out$polity_area_code %in% 999L & out$year == 2016L, ]
  expect_true(is.na(row_2016$production))
  expect_true(is.na(row_2016$area_harvested))

  empty <- df[0L, ]
  out_empty <- whep:::.project_to_fabio_regions(
    empty,
    value_cols = c("production", "area_harvested")
  )
  expect_equal(nrow(out_empty), 0L)
  expect_true(all(
    c(
      "polity_area_code",
      "year",
      "item_cbs_code",
      "production",
      "area_harvested"
    ) %in%
      names(out_empty)
  ))
})

test_that(".project_to_fabio_regions validates arguments and ambiguity cleanly", {
  expect_error(
    whep:::.project_to_fabio_regions(tibble::tibble(year = 2015L, value = 1)),
    class = "whep_missing_polity_key"
  )
  expect_error(
    whep:::.project_to_fabio_regions(
      tibble::tibble(polity_code = "ESP-1800-2025", year = 2015L, value = 1),
      value_cols = "missing_col"
    ),
    "missing"
  )
  expect_error(
    whep:::.project_to_fabio_regions(
      tibble::tibble(polity_code = "ESP-1800-2025", year = 2015L, label = "a"),
      value_cols = "label"
    ),
    "numeric"
  )
  expect_error(
    whep:::.project_to_fabio_regions(
      tibble::tibble(polity_code = "ESP-1800-2025", value = 1),
      year_col = "yr"
    ),
    "not present"
  )
  ambiguous <- tibble::tribble(
    ~area_code, ~fabio_code, ~polity_code,
    1L,         1L,          "XXX-1900-2025",
    2L,         2L,          "XXX-1900-2025"
  )
  expect_error(
    whep:::.fabio_region_lookup(ambiguous),
    "Ambiguous"
  )
})

test_that(".project_to_fabio_regions handles data.table without selfref leak", {
  df <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs_code, ~production,
    "SYR-1967-2025", 2015L,          2511L,       100.5,
    "MKD-1991-2025", 2015L,          2511L,        25.5,
    "ESP-1800-2025", 2015L,          2511L,       500.0
  )
  dt <- data.table::as.data.table(df)
  dt_copy <- data.table::copy(dt)

  out_ann_df <- whep:::.project_to_fabio_regions(df)
  out_ann_dt <- whep:::.project_to_fabio_regions(dt)
  expect_identical(out_ann_dt, out_ann_df)
  expect_null(attr(out_ann_dt, ".internal.selfref"))
  expect_identical(dt, dt_copy)

  out_agg_df <- whep:::.project_to_fabio_regions(df, value_cols = "production")
  out_agg_dt <- whep:::.project_to_fabio_regions(dt, value_cols = "production")
  expect_identical(out_agg_dt, out_agg_df)
  expect_null(attr(out_agg_dt, ".internal.selfref"))
})

test_that(".project_to_fabio_regions preserves restricted provenance", {
  r_mark <- whep::whep_carry_access(
    tibble::tibble(data_access = "restricted")
  )
  df <- tibble::tribble(
    ~polity_code,    ~year, ~production,
    "SYR-1967-2025", 2015L,       100.0,
    "MKD-1991-2025", 2015L,        25.0
  )
  r_tbl <- whep::whep_carry_access(df, r_mark)
  r_dt <- whep::whep_carry_access(data.table::as.data.table(df), r_mark)

  out_tbl_ann <- whep:::.project_to_fabio_regions(r_tbl)
  out_tbl_agg <- whep:::.project_to_fabio_regions(
    r_tbl,
    value_cols = "production"
  )
  out_dt_ann <- whep:::.project_to_fabio_regions(r_dt)
  out_dt_agg <- whep:::.project_to_fabio_regions(
    r_dt,
    value_cols = "production"
  )

  expect_identical(whep::whep_data_access(out_tbl_ann), "restricted")
  expect_identical(whep::whep_data_access(out_tbl_agg), "restricted")
  expect_identical(whep::whep_data_access(out_dt_ann), "restricted")
  expect_identical(whep::whep_data_access(out_dt_agg), "restricted")
  expect_null(attr(out_dt_ann, ".internal.selfref"))
  expect_null(attr(out_dt_agg, ".internal.selfref"))
})

test_that(".project_to_fabio_regions rejects conflicting and invalid cols", {
  df <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    polity_area_code = 203L,
    year = 2015L,
    val = 10
  )
  expect_error(
    whep:::.project_to_fabio_regions(df, value_cols = "year"),
    "overlap|key"
  )
  expect_error(
    whep:::.project_to_fabio_regions(df, value_cols = "polity_area_code"),
    "overlap|key"
  )
  expect_error(
    whep:::.project_to_fabio_regions(df, value_cols = c("val", "val")),
    "duplicate|Duplicate"
  )
  expect_error(
    whep:::.project_to_fabio_regions(df, value_cols = NA_character_),
    "non-empty|missing|NA"
  )
  expect_error(
    whep:::.project_to_fabio_regions(
      df,
      polity_col = "year",
      year_col = "year",
      value_cols = "val"
    ),
    "distinct|same|different"
  )
  expect_error(
    whep:::.project_to_fabio_regions(
      tibble::tibble(polity_code = list("ESP-1800-2025"), year = 2015L, val = 1)
    ),
    "atomic"
  )
  dup_df <- data.frame(
    polity_code = "ESP-1800-2025",
    val = 1,
    val = 2,
    check.names = FALSE
  )
  expect_error(
    whep:::.project_to_fabio_regions(dup_df, value_cols = "val"),
    "duplicate|Duplicate"
  )
})

test_that(".fabio_region_lookup validates schema and carries access", {
  expect_error(
    whep:::.fabio_region_lookup(1:3),
    "data frame"
  )
  expect_error(
    whep:::.fabio_region_lookup(tibble::tibble(
      area_code = 1L,
      fabio_code = 1L
    )),
    "polity_code"
  )
  expect_error(
    whep:::.fabio_region_lookup(tibble::tibble(polity_code = "ESP-1800-2025")),
    "fabio_code|polity_area_code"
  )

  r_mark <- whep::whep_carry_access(
    tibble::tibble(data_access = "restricted")
  )
  cw_dt <- whep::whep_carry_access(
    data.table::data.table(
      polity_code = "ESP-1800-2025",
      area_code = 203L,
      fabio_code = 203L
    ),
    r_mark
  )
  lk <- whep:::.fabio_region_lookup(cw_dt)
  expect_identical(whep::whep_data_access(lk), "restricted")
  expect_null(attr(lk, ".internal.selfref"))
})

test_that(".sum_conserving_na is permutation-invariant for NA/NaN inputs", {
  expect_identical(
    whep:::.sum_conserving_na(c(NA_real_, NaN)),
    whep:::.sum_conserving_na(c(NaN, NA_real_))
  )
  expect_true(is.nan(whep:::.sum_conserving_na(c(NA_real_, NaN))))
  expect_identical(whep:::.sum_conserving_na(c(NA_real_, NA_real_)), NA_real_)
  expect_identical(
    whep:::.sum_conserving_na(c(NA_integer_, NA_integer_)),
    NA_integer_
  )
})
