# Boundary-1 FAOSTAT area reporting windows (whep#884, whep#680, whep#1633).

test_that(".area_reporting_windows says when each area code reports", {
  windows <- whep:::.area_reporting_windows()

  expect_true(all(
    c("area_code", "window_start", "window_end") %in% names(windows)
  ))
  expect_equal(anyDuplicated(windows$area_code), 0L)
  # Belgium-Luxembourg (15) is the FAOSTAT vocabulary until 1999; Belgium (255)
  # and Luxembourg (256) only start at 2000.
  belux <- windows[windows$area_code == 15L, ]
  belgium <- windows[windows$area_code == 255L, ]
  expect_equal(belux$window_end, 1999L)
  expect_equal(belgium$window_start, 2000L)
  # Unfolded successors and predecessors each keep their own reporting window.
  expect_equal(windows$window_end[windows$area_code == 206L], 2011L)
  expect_equal(windows$window_start[windows$area_code == 276L], 2012L)
  expect_equal(windows$window_start[windows$area_code == 277L], 2012L)
  expect_equal(windows$window_end[windows$area_code == 62L], 1992L)
  expect_equal(windows$window_start[windows$area_code == 238L], 1993L)
})

test_that(".off_window_area_years flags a source's wrong-vintage area-years", {
  # FishStat's shape: Belgium keyed 255 in 1976-1999, when the territory
  # reports as 15. Area 15 in the same years is on-window and must not flag.
  dt <- tibble::tribble(
    ~area_code, ~year, ~value,
    255L,       1976L, 1,
    255L,       1990L, 1,
    15L,        1990L, 1,
    255L,       2000L, 1
  )

  off <- whep:::.off_window_area_years(dt)

  expect_equal(off$area_code, 255L)
  expect_equal(off$rows, 2L)
  expect_equal(off$year_min, 1976L)
  expect_equal(off$year_max, 1990L)
})

test_that(".off_window_area_years checks unfolded areas on their own windows", {
  on_window <- tibble::tribble(
    ~area_code, ~year, ~value,
    206L,       2011L, 1,
    276L,       2015L, 1,
    277L,       2015L, 1,
    62L,        1990L, 1,
    238L,       2000L, 1
  )
  off_window <- tibble::tribble(
    ~area_code, ~year, ~value,
    206L,       2015L, 1,
    238L,       1990L, 1
  )

  expect_equal(nrow(whep:::.off_window_area_years(on_window)), 0L)
  expect_setequal(
    whep:::.off_window_area_years(off_window)$area_code,
    c(206L, 238L)
  )
})

test_that(".reported_bucket_years tracks each area's reporting window", {
  reported <- whep:::.reported_bucket_years(c(1990L, 2000L, 2011L, 2015L))

  expect_true(1990L %in% reported$year[reported$area_code == 62L])
  expect_false(2000L %in% reported$year[reported$area_code == 62L])
  expect_false(1990L %in% reported$year[reported$area_code == 238L])
  expect_true(2000L %in% reported$year[reported$area_code == 238L])
  expect_true(2011L %in% reported$year[reported$area_code == 206L])
  expect_false(2015L %in% reported$year[reported$area_code == 206L])
  expect_true(2015L %in% reported$year[reported$area_code == 276L])
  expect_true(2015L %in% reported$year[reported$area_code == 277L])
  # Nothing reports Belgium (255) before 2000.
  expect_false(1990L %in% reported$year[reported$area_code == 255L])
  expect_true(2000L %in% reported$year[reported$area_code == 255L])
})

test_that(".off_window_area_years tolerates empty and column-less input", {
  empty <- tibble::tibble(area_code = integer(), year = integer())

  expect_equal(nrow(whep:::.off_window_area_years(empty)), 0L)
  expect_equal(nrow(whep:::.off_window_area_years(tibble::tibble(x = 1))), 0L)
})

test_that(".warn_off_window_area_years names the area and can be silenced", {
  dt <- tibble::tribble(
    ~area_code, ~year, ~value,
    255L,       1990L, 1
  )

  expect_warning(
    whep:::.warn_off_window_area_years(dt, "fishstat-trade"),
    "255"
  )
  withr::local_options(whep.warn_area_vintage = FALSE)
  expect_no_warning(
    whep:::.warn_off_window_area_years(dt, "fishstat-trade")
  )
})

test_that(".warn_off_window_area_years is silent on an on-window source", {
  dt <- tibble::tribble(
    ~area_code, ~year, ~value,
    15L,        1990L, 1,
    255L,       2010L, 1
  )

  expect_no_warning(whep:::.warn_off_window_area_years(dt, "faostat-fbs-old"))
})

test_that(".abort_if_off_window_areas aborts on a created area-year", {
  dt <- tibble::tribble(
    ~area_code, ~year, ~value,
    255L,       1990L, 1
  )

  expect_error(
    whep:::.abort_if_off_window_areas(dt),
    class = "whep_error_off_window_area_year"
  )
  expect_no_error(
    whep:::.abort_if_off_window_areas(
      tibble::tribble(~area_code, ~year, ~value, 15L, 1990L, 1)
    )
  )
})

# Source coverage dates do not establish territorial validity (whep#1633).
test_that("off-window diagnostics separate source coverage from polity validity", {
  withr::local_options(whep.warn_area_vintage = TRUE)
  input <- tibble::tribble(
    ~area_code, ~year, ~value,
    180L,       1995L, 1
  )
  resolved <- whep::add_polity_code(input, backcast_anchor = -Inf)
  expect_false(is.na(resolved$polity_code))
  expect_lte(resolved$polity_start_year, resolved$year)
  expect_gt(resolved$polity_end_year, resolved$year)
  before <- serialize(resolved, NULL)
  off <- whep:::.off_window_area_years(resolved)
  expect_equal(off$area_code, 180L)
  expect_equal(off$window_start, 2000L)
  cnd <- rlang::catch_cnd(
    whep:::.warn_off_window_area_years(resolved, "fishstat-trade fixture"),
    classes = "warning"
  )
  expect_s3_class(cnd, "warning")
  text <- stringr::str_squish(conditionMessage(cnd))
  expect_match(text, "recorded FAOSTAT reporting window")
  expect_match(text, "does not establish")
  expect_match(text, "180")
  expect_match(text, "1995-1995")
  expect_false(stringr::str_detect(
    text,
    "cannot join|would duplicate|reports under a different"
  ))
  expect_identical(serialize(resolved, NULL), before)
})

test_that("the off-window CBS guard retains its policy without inferring territory", {
  input <- tibble::tribble(~area_code, ~year, ~value, 180L, 1995L, 1)
  cnd <- rlang::catch_cnd(whep:::.abort_if_off_window_areas(input))
  expect_s3_class(cnd, "whep_error_off_window_area_year")
  text <- stringr::str_squish(conditionMessage(cnd))
  expect_match(text, "recorded FAOSTAT reporting window")
  expect_false(stringr::str_detect(
    text,
    "already reports under another|would duplicate"
  ))
  belgium <- tibble::tribble(~area_code, ~year, ~value, 255L, 1990L, 1)
  expect_equal(whep:::.off_window_area_years(belgium)$area_code, 255L)
  expect_warning(whep:::.warn_off_window_area_years(belgium), "255")
  testthat::expect_error(
    whep:::.abort_if_off_window_areas(belgium),
    class = "whep_error_off_window_area_year"
  )
})

test_that(".area_reporting_windows keeps integer schema on edge crosswalks", {
  testthat::with_mocked_bindings(
    .polity_crosswalk = function(include_unmapped = FALSE) {
      data.table::data.table(
        area_code = integer(),
        map_year_start = double(),
        map_year_end = double()
      )
    },
    .package = "whep",
    {
      expect_no_warning(w0 <- whep:::.area_reporting_windows())
      expect_equal(nrow(w0), 0L)
      expect_type(w0$area_code, "integer")
      expect_type(w0$window_start, "integer")
      expect_type(w0$window_end, "integer")
    }
  )

  testthat::with_mocked_bindings(
    .polity_crosswalk = function(include_unmapped = FALSE) {
      data.table::data.table(
        area_code = c(255, 255),
        map_year_start = c(2000, Inf),
        map_year_end = c(2024, 2024)
      )
    },
    .package = "whep",
    {
      expect_no_warning(w1 <- whep:::.area_reporting_windows())
      expect_type(w1$window_start, "integer")
      expect_type(w1$window_end, "integer")
      expect_equal(w1$window_start, 2000L)
      expect_equal(w1$window_end, 2024L)
    }
  )
})

test_that(".reported_bucket_years deduplicates and guards input types", {
  single <- whep:::.reported_bucket_years(2000L)
  duped <- whep:::.reported_bucket_years(c(2000L, 2000L))
  expect_identical(duped, single)

  expect_error(
    whep:::.reported_bucket_years(factor("2000")),
    class = "rlang_error"
  )
  expect_error(
    whep:::.reported_bucket_years("2000"),
    class = "rlang_error"
  )
  expect_no_warning(
    mixed <- whep:::.reported_bucket_years(c(2000, Inf, -Inf, NaN, NA))
  )
  expect_identical(mixed, single)
})

test_that(".off_window_area_keys guards inputs, types and access", {
  expect_error(
    whep:::.off_window_area_keys(list(area_code = 255L, year = 1990L)),
    class = "rlang_error"
  )
  expect_error(
    whep:::.off_window_area_keys(
      tibble::tibble(area_code = factor("255"), year = 1990L)
    ),
    class = "rlang_error"
  )
  expect_error(
    whep:::.off_window_area_keys(
      tibble::tibble(area_code = 255L, year = factor("1990"))
    ),
    class = "rlang_error"
  )
  expect_no_warning(
    off_nf <- whep:::.off_window_area_keys(
      tibble::tibble(area_code = c(255, 255, Inf), year = c(1990, Inf, 1990))
    )
  )
  expect_equal(nrow(off_nf), 1L)
  expect_equal(off_nf$area_code, 255L)
  expect_equal(off_nf$year, 1990L)

  r_plain <- tibble::tibble(
    area_code = 255L,
    year = 1990L,
    data_access = "restricted"
  )
  k_r <- whep:::.off_window_area_keys(r_plain)
  y_r <- whep:::.off_window_area_years(r_plain)
  expect_equal(whep::whep_data_access(k_r), "restricted")
  expect_equal(whep::whep_data_access(y_r), "restricted")
  expect_no_warning(k_r[, extra := 1L])
})

test_that(".warn_off_window_area_years resists glue injection and validates", {
  withr::local_options(whep.warn_area_vintage = TRUE)
  one <- tibble::tribble(~area_code, ~year, ~value, 255L, 1990L, 1)

  cnd_brace <- rlang::catch_cnd(
    whep:::.warn_off_window_area_years(one, "feed_{nonexistent}"),
    classes = "warning"
  )
  expect_s3_class(cnd_brace, "warning")
  expect_true(grepl(
    "feed_{nonexistent}",
    conditionMessage(cnd_brace),
    fixed = TRUE
  ))

  cnd_expr <- rlang::catch_cnd(
    whep:::.warn_off_window_area_years(one, "{stop('boom')}"),
    classes = "warning"
  )
  expect_s3_class(cnd_expr, "warning")
  expect_true(grepl("{stop('boom')}", conditionMessage(cnd_expr), fixed = TRUE))

  two <- tibble::tribble(
    ~area_code, ~year, ~value,
    255L,       1990L, 1,
    206L,       2015L, 1
  )
  cnd_two <- rlang::catch_cnd(
    whep:::.warn_off_window_area_years(two, "fishstat-trade"),
    classes = "warning"
  )
  expect_match(
    stringr::str_squish(conditionMessage(cnd_two)),
    "2 reporting areas in fishstat-trade carry rows"
  )

  expect_error(
    whep:::.warn_off_window_area_years(one, c("a", "b")),
    class = "rlang_error"
  )
  expect_error(
    whep:::.warn_off_window_area_years(one, character(0)),
    class = "rlang_error"
  )
  expect_error(
    whep:::.warn_off_window_area_years(one, NA_character_),
    class = "rlang_error"
  )
})

test_that(".abort_if_off_window_areas pluralizes and validates what", {
  multi <- tibble::tribble(
    ~area_code, ~year, ~value,
    255L,       1990L, 1,
    255L,       1991L, 1,
    206L,       2015L, 1
  )
  cnd <- rlang::catch_cnd(whep:::.abort_if_off_window_areas(multi))
  expect_s3_class(cnd, "whep_error_off_window_area_year")
  msg <- stringr::str_squish(conditionMessage(cnd))
  expect_match(msg, "3 rows would be created")
  expect_match(msg, "Areas 255, 206\\.")

  expect_error(
    whep:::.abort_if_off_window_areas(multi[1L, ], what = c("a", "b")),
    class = "rlang_error"
  )
  cnd_bad <- rlang::catch_cnd(
    whep:::.abort_if_off_window_areas(multi[1L, ], what = character(0))
  )
  expect_false(inherits(cnd_bad, "whep_error_off_window_area_year"))
  expect_s3_class(cnd_bad, "rlang_error")
})
