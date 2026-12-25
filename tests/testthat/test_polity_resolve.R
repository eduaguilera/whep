testthat::test_that(".ensure_polity_key returns df untouched when polity_code exists", {
  df <- tibble::tribble(
    ~polity_code   , ~year , ~value ,
    "ESP-1800-2025", 2015L ,     10 ,
    "FRA-1919-2025", 2015L ,     20
  )
  out <- whep:::.ensure_polity_key(df)
  testthat::expect_identical(out, df)

  # Partial NA stays valid (gaps remain visible, never dropped).
  with_na <- tibble::tribble(
    ~polity_code   , ~year , ~value ,
    "ESP-1800-2025", 2015L ,     10 ,
    NA_character_  , 2015L ,      5
  )
  testthat::expect_identical(whep:::.ensure_polity_key(with_na), with_na)

  # Zero-row character frame returns untouched.
  empty <- tibble::tibble(
    polity_code = character(0L),
    year = integer(0L),
    value = numeric(0L)
  )
  testthat::expect_identical(whep:::.ensure_polity_key(empty), empty)
})

testthat::test_that(".ensure_polity_key validates existing polity_code type and content", {
  numeric_key <- tibble::tibble(polity_code = c(203L, 68L), year = 2015L)
  testthat::expect_error(
    whep:::.ensure_polity_key(numeric_key),
    class = "whep_invalid_polity_key"
  )

  empty_str <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "  "),
    year = 2015L
  )
  testthat::expect_error(
    whep:::.ensure_polity_key(empty_str),
    class = "whep_invalid_polity_key"
  )
})

testthat::test_that(".ensure_polity_key promotes reporting_polity_code preserving columns", {
  df <- tibble::tribble(
    ~area_code , ~reporting_polity_code , ~year , ~value ,
          203L , "ESP-1800-2025"        , 2015L ,     10 ,
          276L , "SDN-2011-2025"        , 2015L ,     20
  )
  out <- whep:::.ensure_polity_key(df)

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_equal(out$polity_code, df$reporting_polity_code)
  testthat::expect_true("reporting_polity_code" %in% names(out))
  testthat::expect_equal(out$value, df$value)

  # Also promotes when polity_code is present but all-NA, and supports custom col.
  all_na <- dplyr::mutate(df, custom_polity = NA_character_)
  out_custom <- whep:::.ensure_polity_key(all_na, polity_col = "custom_polity")
  testthat::expect_equal(out_custom$custom_polity, df$reporting_polity_code)
})

testthat::test_that(".ensure_polity_key resolves (area_code, year) once via add_polity_code", {
  df <- tibble::tribble(
    ~area_code , ~year , ~value ,
           16L , 1965L ,      1 ,
           16L , 2000L ,      2 ,
          203L , 2015L ,      3
  )
  out <- whep:::.ensure_polity_key(df)

  expected <- whep::add_polity_code(df)$polity_code
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_equal(out$polity_code, expected)
  # Only adds polity_code without polluting df with extra metadata columns.
  testthat::expect_identical(
    names(out),
    c("area_code", "year", "value", "polity_code")
  )

  # Custom column names and zero-row input work cleanly.
  custom <- tibble::tibble(
    partner_area = c(16L, 203L),
    yr = c(2000L, 2015L),
    val = c(4, 5)
  )
  out_custom <- whep:::.ensure_polity_key(
    custom,
    year_col = "yr",
    polity_col = "partner_polity",
    area_col = "partner_area"
  )
  testthat::expect_equal(out_custom$partner_polity, expected[2:3])

  empty <- tibble::tibble(area_code = integer(0L), year = integer(0L))
  out_empty <- whep:::.ensure_polity_key(empty)
  testthat::expect_identical(out_empty$polity_code, character(0L))
  testthat::expect_equal(nrow(out_empty), 0L)
})

testthat::test_that(".ensure_polity_key aborts cleanly when territorial keys are missing", {
  # Neither polity_code, reporting_polity_code, nor (area_code, year).
  testthat::expect_error(
    whep:::.ensure_polity_key(tibble::tibble(value = 1)),
    class = "whep_missing_polity_key"
  )
  # area_code without year cannot resolve a year-aware polity.
  testthat::expect_error(
    whep:::.ensure_polity_key(tibble::tibble(area_code = 203L, value = 1)),
    class = "whep_missing_polity_key"
  )
  # year without area_code.
  testthat::expect_error(
    whep:::.ensure_polity_key(tibble::tibble(year = 2015L, value = 1)),
    class = "whep_missing_polity_key"
  )
  # Present polity_code that is all-NA with no fallback keys.
  testthat::expect_error(
    whep:::.ensure_polity_key(tibble::tibble(
      polity_code = NA_character_,
      value = 1
    )),
    class = "whep_missing_polity_key"
  )
})

testthat::test_that(".ensure_polity_key fills partial NA polity_code from fallback keys", {
  mixed <- tibble::tibble(
    year = c(1955L, 1961L),
    polity_code = c("ESP-1800-2025", NA_character_),
    area_code = c(203L, 203L)
  )
  out <- whep:::.ensure_polity_key(mixed)
  testthat::expect_equal(out$polity_code, c("ESP-1800-2025", "ESP-1800-2025"))

  mixed_rep <- tibble::tibble(
    year = c(1955L, 1961L),
    polity_code = c("ESP-1800-2025", NA_character_),
    reporting_polity_code = c(NA_character_, "FRA-1945-2025")
  )
  out_rep <- whep:::.ensure_polity_key(mixed_rep)
  testthat::expect_equal(
    out_rep$polity_code,
    c("ESP-1800-2025", "FRA-1945-2025")
  )

  no_fallback <- tibble::tibble(
    year = c(1955L, 1961L),
    polity_code = c("ESP-1800-2025", NA_character_)
  )
  out_nf <- whep:::.ensure_polity_key(no_fallback)
  testthat::expect_equal(out_nf$polity_code, c("ESP-1800-2025", NA_character_))

  # Fallback order: polity_code, reporting_polity_code, then (area_code, year).
  cascade <- tibble::tribble(
    ~year , ~polity_code   , ~reporting_polity_code , ~area_code ,
    2015L , "ESP-1800-2025", NA_character_          , NA_integer_,
    2015L , NA_character_  , "FRA-1919-2025"        , NA_integer_,
    1965L , NA_character_  , NA_character_          ,        16L ,
    2015L , NA_character_  , NA_character_          , NA_integer_
  )
  out_cascade <- whep:::.ensure_polity_key(cascade)
  testthat::expect_identical(
    out_cascade$polity_code,
    c("ESP-1800-2025", "FRA-1919-2025", "BGD-1947-1971", NA_character_)
  )
})

testthat::test_that(".ensure_polity_key fills partial NA reporting_polity_code from area_code", {
  # Bound CBS frames carry reporting_polity_code on most rows and NA on rows
  # that only bring (area_code, year), such as fiber_tobacco in 2014+.
  bound <- tibble::tribble(
    ~year , ~reporting_polity_code , ~area_code , ~value ,
    2015L , "ESP-1800-2025"        , NA_integer_,     10 ,
    2015L , NA_character_          ,        68L ,     20 ,
    1965L , NA_character_          ,        16L ,     30 ,
    2000L , NA_character_          ,        16L ,     40
  )
  expected <- c(
    "ESP-1800-2025",
    "FRA-1919-2025",
    "BGD-1947-1971",
    "BGD-1971-2025"
  )
  out <- whep:::.ensure_polity_key(bound)
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_identical(out$polity_code, expected)
  testthat::expect_identical(
    out$reporting_polity_code,
    bound$reporting_polity_code
  )

  all_na_pol <- dplyr::mutate(bound, polity_code = NA_character_)
  out_all_na <- whep:::.ensure_polity_key(all_na_pol)
  testthat::expect_identical(out_all_na$polity_code, expected)

  out_custom <- whep:::.ensure_polity_key(bound, polity_col = "custom_polity")
  testthat::expect_identical(out_custom$custom_polity, expected)

  out_rep_col <- whep:::.ensure_polity_key(
    bound,
    polity_col = "reporting_polity_code"
  )
  testthat::expect_identical(out_rep_col$reporting_polity_code, expected)

  with_gaps <- tibble::tribble(
    ~year , ~reporting_polity_code , ~area_code ,
    2015L , "ESP-1800-2025"        ,       203L ,
    2015L , NA_character_          ,        68L ,
    2015L , NA_character_          , NA_integer_,
    2015L , NA_character_          ,     99999L
  )
  out_gaps <- whep:::.ensure_polity_key(with_gaps)
  testthat::expect_identical(
    out_gaps$polity_code,
    c("ESP-1800-2025", "FRA-1919-2025", NA_character_, NA_character_)
  )

  no_area <- tibble::tibble(
    year = c(2015L, 2015L),
    reporting_polity_code = c("ESP-1800-2025", NA_character_)
  )
  out_no_area <- whep:::.ensure_polity_key(no_area)
  testthat::expect_identical(
    out_no_area$polity_code,
    c("ESP-1800-2025", NA_character_)
  )

  out_no_year <- whep:::.ensure_polity_key(bound, year_col = NULL)
  testthat::expect_identical(
    out_no_year$polity_code,
    bound$reporting_polity_code
  )

  empty_rep <- tibble::tibble(
    year = integer(0L),
    reporting_polity_code = character(0L),
    area_code = integer(0L)
  )
  out_empty <- whep:::.ensure_polity_key(empty_rep)
  testthat::expect_equal(nrow(out_empty), 0L)
  testthat::expect_identical(out_empty$polity_code, character(0L))

  bad_rep <- tibble::tibble(
    year = c(2015L, 2015L),
    reporting_polity_code = c("  ", NA_character_),
    area_code = c(203L, 68L)
  )
  testthat::expect_error(
    whep:::.ensure_polity_key(bad_rep),
    class = "whep_invalid_polity_key"
  )
})

testthat::test_that(".add_role_polity_from_labels maps, relocates, replaces, and handles edge cases", {
  labels <- tibble::tribble(
    ~area_code , ~polity_area_code , ~reporting_polity_code , ~reporting_polity_name , ~reporting_polity_has_geometry ,
          203L ,              203L , "ESP-1800-2025"        , "Spain"                , TRUE                           ,
          203L ,              203L , "DUP-IGNORED"          , "Duplicate"            , FALSE                          ,
           10L ,               10L , "AUS-1901-2025"        , "Australia"            , TRUE
  )

  # Standard lookup, unmatched code, NA code, and replacing stale role columns
  tbl <- tibble::tribble(
    ~origin_area , ~origin_polity_code , ~origin_item , ~value ,
            203L , "STALE"             ,        2511L ,     10 ,
             10L , "STALE"             ,        2513L ,     20 ,
            999L , "STALE"             ,        2511L ,     30 ,
     NA_integer_ , "STALE"             ,        2511L ,     40
  )
  out <- whep:::.add_role_polity_from_labels(tbl, labels, "origin")

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_null(attr(out, ".internal.selfref"))
  testthat::expect_identical(
    names(out),
    c(
      "origin_area",
      "origin_polity_code",
      "origin_polity_name",
      "origin_polity_has_geometry",
      "origin_item",
      "value"
    )
  )
  testthat::expect_identical(
    out$origin_polity_code,
    c("ESP-1800-2025", "AUS-1901-2025", NA_character_, NA_character_)
  )
  testthat::expect_identical(
    out$origin_polity_name,
    c("Spain", "Australia", NA_character_, NA_character_)
  )
  testthat::expect_identical(
    out$origin_polity_has_geometry,
    c(TRUE, TRUE, NA, NA)
  )

  # code_column as the final column
  last_col_tbl <- tibble::tibble(value = c(1, 2), target_area = c(10L, 203L))
  out_last <- whep:::.add_role_polity_from_labels(
    last_col_tbl,
    labels,
    "target"
  )
  testthat::expect_identical(
    names(out_last),
    c(
      "value",
      "target_area",
      "target_polity_code",
      "target_polity_name",
      "target_polity_has_geometry"
    )
  )
  testthat::expect_identical(
    out_last$target_polity_code,
    c("AUS-1901-2025", "ESP-1800-2025")
  )

  # Zero-row input preserves column order and types
  empty_tbl <- tibble::tibble(origin_area = integer(0L), value = numeric(0L))
  out_empty <- whep:::.add_role_polity_from_labels(empty_tbl, labels, "origin")
  testthat::expect_equal(nrow(out_empty), 0L)
  testthat::expect_identical(out_empty$origin_polity_code, character(0L))
  testthat::expect_identical(out_empty$origin_polity_name, character(0L))
  testthat::expect_identical(
    out_empty$origin_polity_has_geometry,
    logical(0L)
  )

  # Missing code_column aborts cleanly
  testthat::expect_error(
    whep:::.add_role_polity_from_labels(
      tibble::tibble(value = 1),
      labels,
      "origin"
    ),
    "origin_area"
  )
})

testthat::test_that("polity resolvers preserve data.table immutability, provenance, and cache safety", {
  in_dt <- data.table::data.table(
    area_code = c(203L, 16L, NA_integer_, 203L),
    year = c(2020L, 1965L, 2000L, NA_integer_),
    value = c(40, 10, 30, 20)
  )
  res_add <- whep::add_polity_code(in_dt)
  res_rep <- whep:::.add_reporting_polity_columns(
    in_dt,
    mapping_status = "status"
  )
  res_key <- whep:::.ensure_polity_key(in_dt)

  snap_add <- data.table::copy(res_add)
  snap_rep <- data.table::copy(res_rep)
  snap_key <- data.table::copy(res_key)

  data.table::setorderv(in_dt, "value")
  testthat::expect_identical(res_add, snap_add)
  testthat::expect_identical(res_rep, snap_rep)
  testthat::expect_identical(res_key, snap_key)
  testthat::expect_null(attr(res_add, ".internal.selfref", exact = TRUE))
  testthat::expect_null(attr(res_rep, ".internal.selfref", exact = TRUE))
  testthat::expect_null(attr(res_key, ".internal.selfref", exact = TRUE))

  # Restricted provenance propagates through every resolver boundary.
  res_tbl <- whep::whep_carry_access(
    tibble::tibble(
      area_code = c(203L, 16L),
      year = c(2020L, 1965L),
      data_access = "restricted"
    )
  )
  testthat::expect_identical(
    whep::whep_data_access(whep::add_polity_code(res_tbl)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.add_reporting_polity_columns(res_tbl)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.ensure_polity_key(res_tbl)),
    "restricted"
  )
  native_res <- whep::whep_carry_access(
    tibble::tibble(
      year = 2020L,
      polity_code = "ESP-1978-2025",
      data_access = "restricted"
    )
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.attach_polity_code_metadata(native_res, role = "reporting")
    ),
    "restricted"
  )

  # Empty frames (with and without year) keep exact schema and provenance.
  empty_res <- res_tbl[0L, ]
  out_empty_y <- whep::add_polity_code(empty_res)
  out_empty_ny <- whep::add_polity_code(empty_res, year_column = NULL)
  testthat::expect_identical(nrow(out_empty_y), 0L)
  testthat::expect_identical(nrow(out_empty_ny), 0L)
  testthat::expect_identical(whep::whep_data_access(out_empty_y), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_empty_ny), "restricted")

  # Mocked crosswalk with area_code = -1L never collides with NA area_code.
  fake_cw <- data.table::data.table(
    area_code = c(-1L, 203L),
    area_name = c("Sentinel", "Spain"),
    area_iso3c = c("SEN", "ESP"),
    polity_area_code = c(-1L, 203L),
    polity_code = c("SEN-1900-2025", "ESP-1978-2025"),
    polity_name = c("Sentinel", "Spain"),
    polity_start_year = c(1900L, 1978L),
    polity_end_year = c(2025L, 2025L),
    mapping_status = c("matched", "matched"),
    has_geometry = c(TRUE, TRUE),
    polity_type = c("national", "national")
  )
  testthat::local_mocked_bindings(
    .polity_crosswalk = function(include_unmapped = TRUE) {
      data.table::copy(fake_cw)
    },
    .package = "whep"
  )
  na_out <- whep::add_polity_code(
    tibble::tibble(area_code = c(NA_integer_, 203L)),
    year_column = NULL
  )
  testthat::expect_identical(
    na_out$polity_code,
    c(NA_character_, "ESP-1978-2025")
  )
})

testthat::test_that("polity resolvers preserve custom non-standard input attributes", {
  mix_tbl <- tibble::tibble(year = 1955L, residue_kgdm_kgfm = 0.85)

  native_df <- tibble::tibble(
    year = 1955L,
    polity_code = "ESP-1978-2025",
    value = 10
  )
  attr(native_df, "residue_feed_kgdm") <- mix_tbl
  attr(native_df, "custom_tag") <- "keep_me"

  out_native_rep <- whep:::.add_reporting_polity_columns(native_df)
  testthat::expect_identical(attr(out_native_rep, "residue_feed_kgdm"), mix_tbl)
  testthat::expect_identical(attr(out_native_rep, "custom_tag"), "keep_me")

  partner_df <- tibble::tibble(
    year = 1955L,
    partner_polity_code = "ESP-1978-2025",
    value = 10
  )
  attr(partner_df, "residue_feed_kgdm") <- mix_tbl
  out_partner <- whep:::.add_partner_polity_columns(partner_df)
  testthat::expect_identical(attr(out_partner, "residue_feed_kgdm"), mix_tbl)

  area_dt <- data.table::data.table(area_code = 203L, year = 2020L, value = 5)
  data.table::setkeyv(area_dt, "area_code")
  attr(area_dt, "residue_feed_kgdm") <- mix_tbl

  out_add <- whep::add_polity_code(area_dt)
  out_rep <- whep:::.add_reporting_polity_columns(area_dt)
  out_key <- whep:::.ensure_polity_key(area_dt)
  for (res in list(out_add, out_rep, out_key)) {
    testthat::expect_identical(attr(res, "residue_feed_kgdm"), mix_tbl)
    testthat::expect_null(attr(res, ".internal.selfref", exact = TRUE))
    testthat::expect_null(attr(res, "sorted", exact = TRUE))
    testthat::expect_null(attr(res, "index", exact = TRUE))
  }

  # Restricted provenance and custom attributes coexist cleanly.
  res_df <- whep::whep_carry_access(
    dplyr::mutate(native_df, data_access = "restricted")
  )
  attr(res_df, "residue_feed_kgdm") <- mix_tbl
  out_both <- whep:::.add_reporting_polity_columns(res_df)
  testthat::expect_identical(attr(out_both, "residue_feed_kgdm"), mix_tbl)
  testthat::expect_identical(whep::whep_data_access(out_both), "restricted")
  testthat::expect_identical(class(out_both)[[1L]], "whep_restricted_tbl")
})
