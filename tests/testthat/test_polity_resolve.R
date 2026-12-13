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
})
