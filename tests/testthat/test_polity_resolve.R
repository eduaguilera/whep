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

testthat::test_that("add_polity_code resolves splits, boundary years, unmapped areas, and defaults", {
  # Area 16 transitions East Pakistan -> Bangladesh at 1971 (half-open span)
  # Areas 206/276/277 track Sudan split; Area 23 spans three Belize periods
  tbl <- tibble::tribble(
    ~area_code , ~year ,
           16L , 1946L ,
           16L , 1947L ,
           16L , 1970L ,
           16L , 1971L ,
           16L , 2025L ,
           16L , 2030L ,
          206L , 2011L ,
          276L , 2012L ,
          277L , 2012L ,
           23L , 1969L ,
           23L , 1970L ,
           23L , 1981L ,
           24L , 2020L ,
        99999L , 2020L ,
    NA_integer_, 2020L ,
          203L , NA_integer_
  )
  out <- whep::add_polity_code(tbl)

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_identical(nrow(out), nrow(tbl))
  testthat::expect_identical(
    out$polity_code,
    c(
      "BGD-1947-1971",
      "BGD-1947-1971",
      "BGD-1947-1971",
      "BGD-1971-2025",
      "BGD-1971-2025",
      "BGD-1971-2025",
      "SUD-1956-2011",
      "SDN-2011-2025",
      "SSD-2011-2025",
      "BLZ-1886-1970",
      "BLZ-1970-1981",
      "BLZ-1981-2025",
      NA_character_,
      NA_character_,
      NA_character_,
      "ESP-1800-2025"
    )
  )
  testthat::expect_identical(
    out$mapping_status,
    c(
      "backcast_anchor",
      "matched",
      "matched",
      "matched",
      "matched",
      "out_of_span",
      "manual",
      "matched",
      "matched",
      "matched",
      "matched",
      "matched",
      "unmapped",
      NA_character_,
      NA_character_,
      "out_of_span"
    )
  )

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(
      out,
      c("polity_code", "polity_name", "mapping_status", "has_geometry")
    )
    pointblank::expect_col_vals_in_set(
      out[!is.na(out$mapping_status), ],
      "mapping_status",
      c("matched", "manual", "backcast_anchor", "out_of_span", "unmapped")
    )
  }

  # Without a year column or with year_column = NULL uses current/default mapping
  no_yr <- tibble::tibble(area_code = c(16L, 23L, 24L, 99999L))
  out_ny1 <- whep::add_polity_code(no_yr)
  out_ny2 <- whep::add_polity_code(
    dplyr::mutate(no_yr, year = 1965L),
    year_column = NULL
  )
  testthat::expect_identical(
    out_ny1$polity_code,
    c("BGD-1971-2025", "BLZ-1981-2025", NA_character_, NA_character_)
  )
  testthat::expect_identical(out_ny2$polity_code, out_ny1$polity_code)

  # Custom column names and overwriting pre-existing stale metadata columns
  custom <- tibble::tibble(
    raw_area = c(16L, 203L),
    yr = c(1965L, 2020L),
    mapping_status = c("stale", "stale"),
    polity_name = c("Old1", "Old2")
  )
  out_cust <- whep::add_polity_code(
    custom,
    code_column = "raw_area",
    year_column = "yr",
    polity_code_column = "resolved_polity"
  )
  testthat::expect_true("resolved_polity" %in% names(out_cust))
  testthat::expect_false("polity_code" %in% names(out_cust))
  testthat::expect_identical(
    out_cust$resolved_polity,
    c("BGD-1947-1971", "ESP-1800-2025")
  )
  testthat::expect_identical(out_cust$mapping_status, c("matched", "matched"))

  # Missing required code_column aborts cleanly
  testthat::expect_error(
    whep::add_polity_code(tibble::tibble(year = 2020L)),
    "area_code"
  )
})

testthat::test_that("backcast_anchor and backcast_polity modes label pre-anchor rows accurately", {
  # Area 16 changed after 1961; areas 248 and 15 have no 2023 polity
  tbl <- tibble::tribble(
    ~area_code , ~year ,
           16L , 1950L ,
           16L , 1965L ,
          248L , 1940L ,
           15L , 1950L ,
           15L , 2005L ,
          203L , 1950L
  )

  out_anc <- whep::add_polity_code(tbl, backcast_polity = "anchor")
  out_pd <- whep::add_polity_code(tbl, backcast_polity = "present_day")

  testthat::expect_identical(
    out_anc$polity_code,
    c(
      "BGD-1947-1971",
      "BGD-1947-1971",
      "F248-1947-1991",
      "BLX-1850-1999",
      NA_character_,
      "ESP-1800-2025"
    )
  )
  testthat::expect_identical(
    out_anc$mapping_status,
    c(
      "matched",
      "matched",
      "backcast_anchor",
      "matched",
      NA_character_,
      "matched"
    )
  )
  # present_day relabels pre-anchor area 16 to BGD-1971-2025 (backcast_anchor),
  # while dissolved 248 and 15 retain their anchor polities
  testthat::expect_identical(
    out_pd$polity_code,
    c(
      "BGD-1971-2025",
      "BGD-1947-1971",
      "F248-1947-1991",
      "BLX-1850-1999",
      NA_character_,
      "ESP-1800-2025"
    )
  )
  testthat::expect_identical(
    out_pd$mapping_status,
    c(
      "backcast_anchor",
      "matched",
      "backcast_anchor",
      "matched",
      NA_character_,
      "matched"
    )
  )

  # Session option whep.backcast_polity governs when backcast_polity = NULL
  withr::local_options(list(whep.backcast_polity = "present_day"))
  out_opt <- whep::add_polity_code(tbl)
  testthat::expect_identical(out_opt$polity_code, out_pd$polity_code)
  testthat::expect_identical(out_opt$mapping_status, out_pd$mapping_status)

  # backcast_anchor = -Inf disables anchoring; pre-start years become out_of_span
  out_strict <- whep::add_polity_code(
    tibble::tibble(area_code = c(16L, 248L), year = c(1946L, 1940L)),
    backcast_anchor = -Inf,
    backcast_polity = "anchor"
  )
  testthat::expect_identical(
    out_strict$mapping_status,
    c("out_of_span", "out_of_span")
  )

  # NA backcast_anchor forces NA lookup year -> stand-in out_of_span
  out_na_anc <- whep::add_polity_code(
    tibble::tibble(area_code = 203L, year = 2020L),
    backcast_anchor = NA_integer_,
    backcast_polity = "anchor"
  )
  testthat::expect_identical(out_na_anc$polity_code, "ESP-1800-2025")
  testthat::expect_identical(out_na_anc$mapping_status, "out_of_span")

  # Invalid backcast_polity argument or option aborts cleanly
  testthat::expect_error(
    whep::add_polity_code(tbl, backcast_polity = "bogus")
  )
  withr::local_options(list(whep.backcast_polity = "invalid_mode"))
  testthat::expect_error(
    whep::add_polity_code(tbl),
    "whep.backcast_polity"
  )
})

testthat::test_that("stand-in preference (forward vs nearest) and aggregate exclusion work", {
  # Synthetic crosswalk omitting optional map_year_* / applies_from_year columns
  # Area 500 has an ended [1900, 1950) period and a future [2000, 2025) period;
  # Area 501 has only an aggregate [1900, 1950) period (excluded from fallback).
  mock_cw <- data.table::data.table(
    area_code = c(500L, 500L, 501L),
    area_name = c("Mockland", "Mockland", "MockAgg"),
    area_iso3c = c("MCK", "MCK", "MAG"),
    polity_area_code = c(500L, 500L, 501L),
    polity_code = c("MCK-1900-1950", "MCK-2000-2025", "MAG-1900-1950"),
    polity_name = c("Old Mockland", "New Mockland", "Mock Agg"),
    polity_start_year = c(1900L, 2000L, 1900L),
    polity_end_year = c(1950L, 2025L, 1950L),
    mapping_status = c("matched", "matched", "matched"),
    has_geometry = c(TRUE, TRUE, FALSE),
    polity_type = c("national", "national", "aggregate")
  )
  testthat::local_mocked_bindings(
    .polity_crosswalk = function(include_unmapped = TRUE) {
      data.table::copy(mock_cw)
    },
    .package = "whep"
  )

  # Year 1960 is 10 yrs past ended [1900, 1950) and 40 yrs before [2000, 2025)
  query <- tibble::tibble(area_code = c(500L, 501L), year = c(1960L, 1960L))

  withr::local_options(list(whep.polity_stand_in = "forward"))
  out_fwd <- whep::add_polity_code(query, backcast_anchor = -Inf)
  testthat::expect_identical(
    out_fwd$polity_code,
    c("MCK-2000-2025", NA_character_)
  )
  testthat::expect_identical(
    out_fwd$mapping_status,
    c("out_of_span", NA_character_)
  )

  withr::local_options(list(whep.polity_stand_in = "nearest"))
  out_near <- whep::add_polity_code(query, backcast_anchor = -Inf)
  testthat::expect_identical(
    out_near$polity_code,
    c("MCK-1900-1950", NA_character_)
  )
  testthat::expect_identical(
    out_near$mapping_status,
    c("out_of_span", NA_character_)
  )

  # Invalid stand-in option aborts when fallback runs
  withr::local_options(list(whep.polity_stand_in = "bad_option"))
  testthat::expect_error(
    whep::add_polity_code(query, backcast_anchor = -Inf),
    "whep.polity_stand_in"
  )
})

testthat::test_that(".pack_area_year and unpacked fallback maintain exact parity and cache safety", {
  # Direct checks on .pack_area_year() boundary cases
  testthat::expect_null(whep:::.pack_area_year(integer(0L)))
  testthat::expect_null(whep:::.pack_area_year("203"))
  testthat::expect_null(whep:::.pack_area_year(c(-1L, 203L)))
  testthat::expect_null(whep:::.pack_area_year(c(100000L, 203L)))
  testthat::expect_null(whep:::.pack_area_year(c(203.5, 16)))
  testthat::expect_null(whep:::.pack_area_year(c(Inf, 16)))
  testthat::expect_null(whep:::.pack_area_year(203L, "2020"))
  testthat::expect_null(whep:::.pack_area_year(203L, -1L))
  testthat::expect_null(whep:::.pack_area_year(203L, 10000L))
  testthat::expect_null(whep:::.pack_area_year(203, 2020.5))

  # Valid integer and whole-number double inputs pack without NA collisions
  p_no_yr <- whep:::.pack_area_year(c(203L, NA_integer_, 0L))
  testthat::expect_identical(p_no_yr, c(203L, -1L, 0L))
  p_with_yr <- whep:::.pack_area_year(
    c(203, 203, NA_real_, 16),
    c(2020, NA_real_, 2020, 1965)
  )
  testthat::expect_identical(
    p_with_yr,
    c(2032020L, -205L, -1L, 161965L)
  )

  # Packed path vs unpacked fallback (triggered by negative/large area_code)
  core_tbl <- tibble::tribble(
    ~area_code , ~year ,
          203L , 2020L ,
           16L , 1965L ,
           16L , 2000L ,
          203L , NA_integer_,
    NA_integer_, 2020L
  )
  unp_tbl <- dplyr::bind_rows(
    tibble::tibble(area_code = -5L, year = 2020L),
    core_tbl
  )
  res_packed <- whep::add_polity_code(core_tbl)
  res_unp <- whep::add_polity_code(unp_tbl)
  testthat::expect_true(is.na(res_unp$polity_code[[1L]]))
  testthat::expect_identical(
    res_unp[-1L, c("polity_code", "mapping_status", "polity_area_code")],
    res_packed[, c("polity_code", "mapping_status", "polity_area_code")]
  )

  # Unpacked path without year (negative area_code) matches packed path
  res_ny_pack <- whep::add_polity_code(
    tibble::tibble(area_code = c(203L, 16L, NA_integer_)),
    year_column = NULL
  )
  res_ny_unp <- whep::add_polity_code(
    tibble::tibble(area_code = c(-5L, 203L, 16L, NA_integer_)),
    year_column = NULL
  )
  testthat::expect_true(is.na(res_ny_unp$polity_code[[1L]]))
  testthat::expect_identical(
    res_ny_unp$polity_code[-1L],
    res_ny_pack$polity_code
  )

  # Partial cache hit: warm slot on one subset, then query superset with new keys
  warm <- whep::add_polity_code(
    tibble::tibble(area_code = c(203L, 16L), year = c(2019L, 1968L))
  )
  superset <- whep::add_polity_code(
    tibble::tibble(
      area_code = c(203L, 16L, 23L, 276L),
      year = c(2019L, 1968L, 1975L, 2015L)
    )
  )
  testthat::expect_identical(superset$polity_code[c(1L, 2L)], warm$polity_code)
  testthat::expect_identical(
    superset$polity_code[c(3L, 4L)],
    c("BLZ-1970-1981", "SDN-2011-2025")
  )
})

testthat::test_that("reporting, partner, keyed, native metadata, and label helpers behave consistently", {
  # Area-based reporting & partner columns across none / flag / status modes
  rep_in <- tibble::tribble(
    ~val , ~area_code , ~year ,
      10 ,        16L , 1965L ,
      20 ,        16L , 2030L
  )
  r_none <- whep:::.add_reporting_polity_columns(
    rep_in,
    mapping_status = "none"
  )
  testthat::expect_identical(
    names(r_none),
    c(
      "year",
      "area_code",
      "polity_area_code",
      "reporting_polity_code",
      "reporting_polity_name",
      "reporting_polity_has_geometry",
      "val"
    )
  )

  r_flag <- whep:::.add_reporting_polity_columns(
    r_none,
    mapping_status = "flag"
  )
  testthat::expect_identical(
    r_flag$reporting_polity_out_of_span,
    c(FALSE, TRUE)
  )
  testthat::expect_false("reporting_mapping_status" %in% names(r_flag))

  # Re-running with "status" drops prior "flag" column cleanly
  r_stat <- whep:::.add_reporting_polity_columns(
    r_flag,
    mapping_status = "status"
  )
  testthat::expect_identical(
    r_stat$reporting_mapping_status,
    c("matched", "out_of_span")
  )
  testthat::expect_false("reporting_polity_out_of_span" %in% names(r_stat))

  # Session option whep.polity_mapping_status governs default mode and validates
  withr::local_options(list(whep.polity_mapping_status = "flag"))
  r_opt <- whep:::.add_reporting_polity_columns(rep_in)
  testthat::expect_identical(r_opt$reporting_polity_out_of_span, c(FALSE, TRUE))

  withr::local_options(list(whep.polity_mapping_status = "bad_status"))
  testthat::expect_error(
    whep:::.add_reporting_polity_columns(rep_in),
    "whep.polity_mapping_status"
  )
  withr::local_options(list(whep.polity_mapping_status = "none"))

  # Partner area_code_partner path + restricted provenance propagation
  part_in <- whep::whep_carry_access(
    tibble::tibble(
      year = c(1965L, 2030L),
      area_code_partner = c(16L, 16L),
      val = c(1, 2),
      data_access = "restricted"
    )
  )
  p_stat <- whep:::.add_partner_polity_columns(
    part_in,
    mapping_status = "status"
  )
  testthat::expect_identical(
    p_stat$partner_polity_code,
    c("BGD-1947-1971", "BGD-1971-2025")
  )
  testthat::expect_identical(
    p_stat$partner_mapping_status,
    c("matched", "out_of_span")
  )
  testthat::expect_identical(whep::whep_data_access(p_stat), "restricted")

  # Native polity_code metadata attachment (reporting & partner, factor, 0-row)
  nat_in <- tibble::tibble(
    year = c(1940L, 1965L, 1980L, 2020L),
    polity_code = factor(c(
      "BGD-1947-1971",
      "BGD-1947-1971",
      "BGD-1947-1971",
      "UNKNOWN-9999"
    ))
  )
  nat_stat <- whep:::.add_reporting_polity_columns(
    nat_in,
    mapping_status = "status"
  )
  testthat::expect_identical(
    nat_stat$reporting_mapping_status,
    c("out_of_span", "matched", "out_of_span", "unmapped")
  )
  testthat::expect_true(is.na(nat_stat$reporting_polity_name[[4L]]))
  testthat::expect_true(is.na(nat_stat$reporting_polity_has_geometry[[4L]]))

  # Switching native metadata from status -> flag drops prior status column
  nat_flag <- whep:::.attach_polity_code_metadata(
    nat_stat,
    role = "reporting",
    mapping_status = "flag"
  )
  testthat::expect_identical(
    nat_flag$reporting_polity_out_of_span,
    c(TRUE, FALSE, TRUE, FALSE)
  )
  testthat::expect_false("reporting_mapping_status" %in% names(nat_flag))

  # Native partner metadata without year column and 0-row table
  p_nat <- tibble::tibble(
    partner_polity_code = c("ESP-1800-2025", "NOPE-9999"),
    partner_polity_name = c("Custom Spain", NA_character_)
  )
  p_nat_out <- whep:::.add_partner_polity_columns(
    p_nat,
    mapping_status = "status"
  )
  testthat::expect_identical(
    p_nat_out$partner_polity_name,
    c("Custom Spain", NA_character_)
  )
  testthat::expect_identical(
    p_nat_out$partner_mapping_status,
    c("matched", "unmapped")
  )
  p_nat_0 <- whep:::.attach_polity_code_metadata(
    p_nat[0L, ],
    role = "partner",
    mapping_status = "flag"
  )
  testthat::expect_equal(nrow(p_nat_0), 0L)
  testthat::expect_identical(p_nat_0$partner_polity_out_of_span, logical(0L))

  # .add_polity_columns_if_keyed() skips unkeyed tables and resolves keyed ones
  unkeyed <- tibble::tibble(region = "EU", value = 42)
  testthat::expect_identical(
    whep:::.add_polity_columns_if_keyed(unkeyed),
    unkeyed
  )
  testthat::expect_true(
    "reporting_polity_code" %in%
      names(whep:::.add_polity_columns_if_keyed(rep_in))
  )
  testthat::expect_true(
    "reporting_polity_name" %in%
      names(whep:::.add_polity_columns_if_keyed(nat_in))
  )

  # .add_label_polity_cols() and .add_role_polity_from_labels() character join & access
  testthat::expect_error(
    whep:::.add_label_polity_cols(tibble::tibble(x = 1L)),
    "area_code"
  )
  lbl_base <- tibble::tibble(area_code = c(16L, 203L))
  lbl_65 <- whep:::.add_label_polity_cols(lbl_base, year = 1965L)
  lbl_00 <- whep:::.add_label_polity_cols(lbl_base, year = 2000L)
  testthat::expect_false("year" %in% names(lbl_65))
  testthat::expect_identical(
    lbl_65$reporting_polity_code,
    c("BGD-1947-1971", "ESP-1800-2025")
  )
  testthat::expect_identical(
    lbl_00$reporting_polity_code,
    c("BGD-1971-2025", "ESP-1800-2025")
  )
  # Already populated labels return unchanged
  testthat::expect_identical(whep:::.add_label_polity_cols(lbl_65), lbl_65)

  # Character key match (chmatch branch) and restricted provenance from labels
  lbl_chr <- whep::whep_carry_access(
    tibble::tibble(
      area_code = c("A1", "A2"),
      polity_area_code = c(203L, 10L),
      reporting_polity_code = c("ESP-1800-2025", "AUS-1901-2025"),
      reporting_polity_name = c("Spain", "Australia"),
      reporting_polity_has_geometry = c(TRUE, TRUE),
      data_access = "restricted"
    )
  )
  tbl_chr <- tibble::tibble(
    origin_area = c("A2", "A1", "MISSING"),
    v = c(1L, 2L, 3L)
  )
  out_chr <- whep:::.add_role_polity_from_labels(tbl_chr, lbl_chr, "origin")
  testthat::expect_identical(
    out_chr$origin_polity_code,
    c("AUS-1901-2025", "ESP-1800-2025", NA_character_)
  )
  testthat::expect_identical(whep::whep_data_access(out_chr), "restricted")

  # Remaining .ensure_polity_key() validation & fallback branches
  testthat::expect_error(whep:::.ensure_polity_key(list(a = 1)), "data frame")
  testthat::expect_error(
    whep:::.ensure_polity_key(rep_in, polity_col = c("a", "b")),
    "single column name"
  )
  testthat::expect_error(
    whep:::.ensure_polity_key(rep_in, area_col = NULL, year_col = NULL),
    class = "whep_missing_polity_key"
  )
  # Non-character reporting_polity_code is skipped when filling partial NA polity_code
  non_chr_rep <- tibble::tibble(
    year = c(1965L, 2000L),
    polity_code = c("ESP-1800-2025", NA_character_),
    reporting_polity_code = c(1L, 2L),
    area_code = c(203L, 16L)
  )
  out_ncr <- whep:::.ensure_polity_key(non_chr_rep)
  testthat::expect_identical(
    out_ncr$polity_code,
    c("ESP-1800-2025", "BGD-1971-2025")
  )
})

testthat::test_that("add_polity_code replaces custom polity_code_column cleanly and preserves unrelated polity_code", {
  base_tbl <- tibble::tibble(
    area_code = c(16L, 203L),
    year = c(1965L, 2020L),
    polity_code = c("UNRELATED-1", "UNRELATED-2"),
    custom_polity = c("STALE-1", "STALE-2")
  )
  attr(base_tbl, "custom_tag") <- "keep_me"
  restricted_src <- whep:::.mark_restricted_derived(tibble::tibble(x = 1L))
  tbl_in <- whep::whep_carry_access(base_tbl, restricted_src)

  # Standard year-aware path
  out <- whep::add_polity_code(tbl_in, polity_code_column = "custom_polity")
  testthat::expect_identical(anyDuplicated(names(out)), 0L)
  testthat::expect_identical(
    out$custom_polity,
    c("BGD-1947-1971", "ESP-1800-2025")
  )
  testthat::expect_identical(out$polity_code, c("UNRELATED-1", "UNRELATED-2"))
  testthat::expect_identical(attr(out, "custom_tag"), "keep_me")
  testthat::expect_identical(whep::whep_data_access(out), "restricted")

  # Year-less (current/default) path
  out_ny <- whep::add_polity_code(
    tbl_in,
    year_column = NULL,
    polity_code_column = "custom_polity"
  )
  testthat::expect_identical(anyDuplicated(names(out_ny)), 0L)
  testthat::expect_identical(
    out_ny$custom_polity,
    c("BGD-1971-2025", "ESP-1800-2025")
  )
  testthat::expect_identical(
    out_ny$polity_code,
    c("UNRELATED-1", "UNRELATED-2")
  )
  testthat::expect_identical(attr(out_ny, "custom_tag"), "keep_me")
  testthat::expect_identical(whep::whep_data_access(out_ny), "restricted")

  # 0-row path
  out_0 <- whep::add_polity_code(
    tbl_in[0L, ],
    polity_code_column = "custom_polity"
  )
  testthat::expect_identical(anyDuplicated(names(out_0)), 0L)
  testthat::expect_true("polity_code" %in% names(out_0))
  testthat::expect_true("custom_polity" %in% names(out_0))
  testthat::expect_identical(out_0$polity_code, character(0L))
  testthat::expect_identical(out_0$custom_polity, character(0L))
  testthat::expect_identical(whep::whep_data_access(out_0), "restricted")

  # Non-fast-packed path (fractional years)
  tbl_frac <- dplyr::mutate(tbl_in, year = c(1965.5, 2020.5)) |>
    whep::whep_carry_access(restricted_src)
  attr(tbl_frac, "custom_tag") <- "keep_frac"
  out_frac <- whep::add_polity_code(
    tbl_frac,
    polity_code_column = "custom_polity"
  )
  testthat::expect_identical(anyDuplicated(names(out_frac)), 0L)
  testthat::expect_identical(
    out_frac$custom_polity,
    c("BGD-1947-1971", "ESP-1800-2025")
  )
  testthat::expect_identical(
    out_frac$polity_code,
    c("UNRELATED-1", "UNRELATED-2")
  )
  testthat::expect_identical(attr(out_frac, "custom_tag"), "keep_frac")
  testthat::expect_identical(whep::whep_data_access(out_frac), "restricted")
})

testthat::test_that(".attach_polity_code_metadata drops stale status columns under mapping_status = none", {
  nat_in <- tibble::tibble(
    year = c(1940L, 1965L),
    polity_code = c("BGD-1947-1971", "BGD-1947-1971")
  )
  nat_stat <- whep:::.add_reporting_polity_columns(
    nat_in,
    mapping_status = "status"
  )
  nat_flag <- whep:::.add_reporting_polity_columns(
    nat_in,
    mapping_status = "flag"
  )
  testthat::expect_true("reporting_mapping_status" %in% names(nat_stat))
  testthat::expect_true("reporting_polity_out_of_span" %in% names(nat_flag))

  # Explicit mapping_status = "none" drops both stale status and flag columns
  nat_stat_none <- whep:::.add_reporting_polity_columns(
    nat_stat,
    mapping_status = "none"
  )
  nat_flag_none <- whep:::.add_reporting_polity_columns(
    nat_flag,
    mapping_status = "none"
  )
  testthat::expect_false("reporting_mapping_status" %in% names(nat_stat_none))
  testthat::expect_false(
    "reporting_polity_out_of_span" %in% names(nat_stat_none)
  )
  testthat::expect_false("reporting_mapping_status" %in% names(nat_flag_none))
  testthat::expect_false(
    "reporting_polity_out_of_span" %in% names(nat_flag_none)
  )

  # Default mapping_status = NULL (mode = "none") on re-run also drops them
  withr::local_options(list(whep.polity_mapping_status = "none"))
  nat_stat_def <- whep:::.add_reporting_polity_columns(nat_stat)
  nat_flag_def <- whep:::.add_reporting_polity_columns(nat_flag)
  testthat::expect_false("reporting_mapping_status" %in% names(nat_stat_def))
  testthat::expect_false(
    "reporting_polity_out_of_span" %in% names(nat_flag_def)
  )

  # Partner role behaves identically
  p_nat <- tibble::tibble(
    year = c(1940L, 1965L),
    partner_polity_code = c("BGD-1947-1971", "BGD-1947-1971")
  )
  p_stat <- whep:::.add_partner_polity_columns(p_nat, mapping_status = "status")
  p_flag <- whep:::.add_partner_polity_columns(p_nat, mapping_status = "flag")
  p_stat_none <- whep:::.add_partner_polity_columns(
    p_stat,
    mapping_status = "none"
  )
  p_flag_none <- whep:::.add_partner_polity_columns(
    p_flag,
    mapping_status = "none"
  )
  testthat::expect_false("partner_mapping_status" %in% names(p_stat_none))
  testthat::expect_false("partner_polity_out_of_span" %in% names(p_flag_none))

  # First-pass native table with pre-attached reporting_polity_out_of_span
  # (e.g. .als_resolve_validity_native) keeps flag when mapping_status is NULL,
  # while explicit mapping_status = "none" drops it
  first_pass <- tibble::tibble(
    year = 2000L,
    polity_code = "SSD-2011-2025",
    reporting_polity_out_of_span = TRUE
  )
  fp_keep <- whep:::.add_reporting_polity_columns(first_pass)
  testthat::expect_true("reporting_polity_out_of_span" %in% names(fp_keep))
  testthat::expect_identical(fp_keep$reporting_polity_out_of_span, TRUE)
  fp_drop <- whep:::.add_reporting_polity_columns(
    first_pass,
    mapping_status = "none"
  )
  testthat::expect_false("reporting_polity_out_of_span" %in% names(fp_drop))
})
