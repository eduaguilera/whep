library("testthat")

test_that("trade source data is expanded from year range to single year rows", {
  trade_sources <- tibble::tibble(
    Name = c("a", "b", "c", "d", "e"),
    Trade = c("t1", "t2", "t3", NA, "t5"),
    Info_Format = c("year", "partial_series", "year", "year", "year"),
    Timeline_Start = c(1, 1, 2, 1, 3),
    Timeline_End = c(3, 4, 5, 1, 2),
    Timeline_Freq = c(1, 1, 2, 1, NA),
    `Imp/Exp` = "Imp",
    SACO_link = NA,
  )
  expected <- tibble::tibble(
    Name = c("a_1", "a_2", "a_3", "b", "b", "b", "b", "c_2", "c_4"),
    Trade = c("t1", "t1", "t1", "t2", "t2", "t2", "t2", "t3", "t3"),
    Info_Format = c(
      "year",
      "year",
      "year",
      "partial_series",
      "partial_series",
      "partial_series",
      "partial_series",
      "year",
      "year"
    ),
    Year = c(1, 2, 3, 1, 2, 3, 4, 2, 4),
  )

  actual <-
    trade_sources |>
    expand_trade_sources() |>
    dplyr::ungroup()

  expect_equal(
    dplyr::select(actual, Name, Trade, Info_Format, Year),
    expected
  )
})

test_that("expand_trade_sources aborts clearly on a non-positive
  Timeline_Freq instead of a cryptic seq() error", {
  trade_sources <- tibble::tibble(
    Name = "bad_freq_source",
    Trade = "t1",
    Info_Format = "year",
    Timeline_Start = 1,
    Timeline_End = 3,
    Timeline_Freq = 0,
    `Imp/Exp` = "Imp",
    SACO_link = NA,
  )

  expect_error(
    expand_trade_sources(trade_sources),
    "Timeline_Freq.*positive.*bad_freq_source"
  )
})

test_that(".add_reporter_polity sets NA reporting_polity_code when no years are present", {
  no_years <- tibble::tibble(
    Name = "empty_source",
    Reporter = "France",
    Year = NA_integer_
  )

  out <- whep:::.add_reporter_polity(no_years)
  expect_equal(nrow(out), 1L)
  expect_true("reporting_polity_code" %in% names(out))
  expect_true(is.na(out$reporting_polity_code))
  expect_type(out$reporting_polity_code, "character")
})

test_that("expand_trade_sources handles 0-row and all-NA inputs cleanly", {
  base_tbl <- tibble::tibble(
    Name = character(),
    Reporter = character(),
    Trade = character(),
    Info_Format = character(),
    Timeline_Start = numeric(),
    Timeline_End = numeric(),
    Timeline_Freq = numeric(),
    `Imp/Exp` = character(),
    SACO_link = character()
  )
  out0 <- whep::expand_trade_sources(base_tbl)
  expect_identical(nrow(out0), 0L)
  expect_true(all(
    c(
      "No",
      "Year",
      "Name",
      "ImpExp",
      "In_Saco",
      "reporting_polity_code"
    ) %in%
      names(out0)
  ))

  all_na <- tibble::tibble(
    Name = "x",
    Reporter = "France",
    Trade = NA_character_,
    Info_Format = "year",
    Timeline_Start = 1900,
    Timeline_End = 1901,
    Timeline_Freq = 1,
    `Imp/Exp` = "Imp",
    SACO_link = NA_character_
  )
  out_na <- whep::expand_trade_sources(all_na)
  expect_identical(nrow(out_na), 0L)
  expect_true("reporting_polity_code" %in% names(out_na))
})

test_that("expand_trade_sources handles grouped_df, data.table, and NA Info_Format", {
  tbl <- tibble::tibble(
    Name = c("a", "b"),
    Reporter = c("France", "France"),
    Trade = c("t1", "t2"),
    Info_Format = c("year", "partial_series"),
    Timeline_Start = c(1900, 1902),
    Timeline_End = c(1901, 1903),
    Timeline_Freq = c(1, 1),
    `Imp/Exp` = c("Imp", "Exp"),
    SACO_link = c(NA_character_, "https://example.org")
  )
  expected <- whep::expand_trade_sources(tbl)

  # Grouped input previously produced duplicate No keys and crashed seq()
  out_grp <- whep::expand_trade_sources(dplyr::group_by(tbl, Name))
  expect_identical(out_grp, expected)

  # data.table input produces identical output with no .internal.selfref
  dt <- data.table::as.data.table(tbl)
  out_dt <- whep::expand_trade_sources(dt)
  expect_false(data.table::is.data.table(out_dt))
  expect_null(attr(out_dt, ".internal.selfref", exact = TRUE))
  expect_identical(out_dt, expected)

  # NA Info_Format keeps Name instead of wiping it to NA
  tbl_na_fmt <- dplyr::mutate(tbl, Info_Format = NA_character_)
  out_na_fmt <- whep::expand_trade_sources(tbl_na_fmt)
  expect_identical(out_na_fmt$Name, c("a", "a", "b", "b"))
})

test_that("expand_trade_sources aborts clearly on invalid timelines and inputs", {
  base <- tibble::tibble(
    Name = "src",
    Trade = "t1",
    Info_Format = "year",
    Timeline_Start = 1900,
    Timeline_End = 1902,
    Timeline_Freq = 1,
    `Imp/Exp` = "Imp",
    SACO_link = NA_character_
  )
  expect_error(
    whep::expand_trade_sources(as.list(base)),
    class = "whep_sources_input_error"
  )
  expect_error(
    whep::expand_trade_sources(dplyr::select(base, -"Info_Format")),
    "Info_Format"
  )
  expect_error(
    whep::expand_trade_sources(dplyr::mutate(base, Timeline_Start = 1905)),
    class = "whep_sources_invalid_timeline"
  )
  expect_error(
    whep::expand_trade_sources(dplyr::mutate(base, Timeline_Start = Inf)),
    class = "whep_sources_invalid_timeline"
  )
  expect_error(
    whep::expand_trade_sources(dplyr::mutate(base, Timeline_End = Inf)),
    class = "whep_sources_invalid_timeline"
  )
  expect_error(
    whep::expand_trade_sources(dplyr::mutate(base, Timeline_Freq = Inf)),
    class = "whep_sources_invalid_timeline"
  )
  expect_error(
    whep:::.expand_trade_years(dplyr::mutate(base, Timeline_Freq = NA_real_)),
    class = "whep_sources_invalid_timeline"
  )
})

test_that(".add_reporter_polity preserves caller columns, avoids warnings, and strips selfref", {
  x <- tibble::tibble(
    Reporter = c("France", "France"),
    Year = c(1900, Inf),
    .yr = c(10L, 20L),
    .lbl = c("keep1", "keep2"),
    reporting_polity_code = c("OLD1", "OLD2")
  )
  out <- expect_no_warning(whep:::.add_reporter_polity(x))
  expect_true(all(c(".yr", ".lbl", "reporting_polity_code") %in% names(out)))
  expect_false("reporting_polity_code.x" %in% names(out))
  expect_identical(out$.yr, c(10L, 20L))
  expect_identical(out$.lbl, c("keep1", "keep2"))
  expect_identical(out$reporting_polity_code, c("FRA-1871-1919", NA_character_))

  # data.table input does not mutate caller or leak .internal.selfref
  x_dt <- data.table::data.table(Reporter = "France", Year = 1900L)
  out_dt <- whep:::.add_reporter_polity(x_dt)
  expect_identical(names(x_dt), c("Reporter", "Year"))
  expect_s3_class(out_dt, "tbl_df")
  expect_null(attr(out_dt, ".internal.selfref", exact = TRUE))

  # Restricted access is carried across 0-row and non-empty expansions
  x_r <- whep::whep_carry_access(
    tibble::tibble(
      Name = "a",
      Reporter = "France",
      Trade = "t1",
      Info_Format = "year",
      Timeline_Start = 1900,
      Timeline_End = 1901,
      Timeline_Freq = 1,
      `Imp/Exp` = "Imp",
      SACO_link = NA_character_,
      data_access = "restricted"
    )
  ) |>
    dplyr::select(-"data_access")
  expect_identical(
    whep::whep_data_access(whep::expand_trade_sources(x_r[0, ])),
    "restricted"
  )
})
