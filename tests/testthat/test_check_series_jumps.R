# Fixtures ------------------------------------------------------------

# A single series with a clean level shift 100 -> 300 at 2003. The ratio
# there is 3 (> the 1.6 default high); every other step is flat (ratio 1).
.step_series <- function() {
  tibble::tibble(
    category = "energy",
    year = 2000:2005,
    value = c(100, 100, 100, 300, 300, 300)
  )
}

# Two series with the same 1.7x jump: an "area" series (should be tight) and
# a "yield" series (legitimately volatile).
.two_series <- function() {
  tibble::tibble(
    category = rep(c("area", "yield"), each = 3),
    year = rep(2000:2002, times = 2),
    value = c(100, 100, 170, 100, 100, 170)
  )
}

# check_series_jumps: detection -------------------------------------------

testthat::test_that("a known step flags at the right year and ratio", {
  testthat::skip_if_not_installed("pointblank")
  flags <- whep::check_series_jumps(
    .step_series(),
    value,
    .by = "category",
    verbose = FALSE
  )

  flags |>
    pointblank::expect_col_exists(
      c("category", "year", "prev_value", "value", "ratio", "allowlisted")
    )
  testthat::expect_equal(nrow(flags), 1L)
  testthat::expect_equal(flags$year, 2003L)
  testthat::expect_equal(flags$ratio, 3)
  testthat::expect_equal(flags$prev_value, 100)
  testthat::expect_equal(flags$value, 300)
  testthat::expect_false(flags$allowlisted)
})

# check_series_jumps: allowlist -------------------------------------------

testthat::test_that("a documented break returns allowlisted = TRUE", {
  allow <- tibble::tibble(category = "energy", year = 2003L)
  flags <- whep::check_series_jumps(
    .step_series(),
    value,
    .by = "category",
    allowlist = allow,
    verbose = FALSE
  )

  testthat::expect_equal(nrow(flags), 1L)
  testthat::expect_true(flags$allowlisted)
  testthat::expect_equal(flags$year, 2003L)
})

# check_series_jumps: near-zero gate --------------------------------------

testthat::test_that("onsets below min_value are not flagged", {
  onset <- tibble::tibble(
    category = "solar",
    year = 2000:2003,
    value = c(0.001, 0.001, 0.05, 0.05)
  )

  flags <- whep::check_series_jumps(
    onset,
    value,
    .by = "category",
    min_value = 0.01,
    verbose = FALSE
  )

  # 0.001 -> 0.05 is a 50x jump but the previous value is below min_value.
  testthat::expect_equal(nrow(flags), 0L)
})

# check_series_jumps: consecutive-only ------------------------------------

testthat::test_that("non-consecutive gaps are skipped unless asked", {
  gapped <- tibble::tibble(
    category = "gas",
    year = c(2000L, 2001L, 2005L),
    value = c(100, 100, 300)
  )

  consecutive <- whep::check_series_jumps(
    gapped,
    value,
    .by = "category",
    verbose = FALSE
  )
  testthat::expect_equal(nrow(consecutive), 0L)

  all_pairs <- whep::check_series_jumps(
    gapped,
    value,
    .by = "category",
    consecutive_only = FALSE,
    verbose = FALSE
  )
  testthat::expect_equal(nrow(all_pairs), 1L)
  testthat::expect_equal(all_pairs$year, 2005L)
  testthat::expect_equal(all_pairs$ratio, 3)
})

# check_series_jumps: per-group bands -------------------------------------

testthat::test_that("per-group bands override the global default", {
  # Default 0.55/1.6 flags both 1.7x jumps.
  default_flags <- whep::check_series_jumps(
    .two_series(),
    value,
    .by = "category",
    verbose = FALSE
  )
  testthat::expect_equal(nrow(default_flags), 2L)

  # Widen only the yield band; area stays on the default and remains flagged.
  bands <- tibble::tribble(
    ~category, ~lo, ~hi,
    "area", 0.9, 1.1,
    "yield", 0.4, 2.5
  )
  banded_flags <- whep::check_series_jumps(
    .two_series(),
    value,
    .by = "category",
    bands = bands,
    verbose = FALSE
  )
  testthat::expect_equal(nrow(banded_flags), 1L)
  testthat::expect_equal(banded_flags$category, "area")
})

# check_series_jumps: empty / typed shape ---------------------------------

testthat::test_that("a flat series returns a typed zero-row tibble", {
  flat <- tibble::tibble(
    category = "hydro",
    year = 2000:2004,
    value = c(50, 50, 50, 50, 50)
  )

  flags <- whep::check_series_jumps(
    flat,
    value,
    .by = "category",
    verbose = FALSE
  )

  testthat::expect_s3_class(flags, "tbl_df")
  testthat::expect_equal(nrow(flags), 0L)
  testthat::expect_named(
    flags,
    c("category", "year", "prev_value", "value", "ratio", "allowlisted")
  )
  testthat::expect_type(flags$ratio, "double")
  testthat::expect_type(flags$prev_value, "double")
  testthat::expect_type(flags$allowlisted, "logical")
})

testthat::test_that("integer input yields a double value column", {
  ints <- tibble::tibble(
    category = "energy",
    year = 2000:2002,
    value = c(100L, 100L, 300L)
  )

  flags <- whep::check_series_jumps(
    ints,
    value,
    .by = "category",
    verbose = FALSE
  )

  testthat::expect_equal(nrow(flags), 1L)
  testthat::expect_type(flags$value, "double")
  testthat::expect_type(flags$prev_value, "double")
  testthat::expect_equal(flags$value, 300)
})

# check_series_jumps: ungrouped + validation ------------------------------

testthat::test_that("works without groups and reports cli counts", {
  one <- tibble::tibble(
    year = 2000:2003,
    value = c(10, 10, 40, 40)
  )

  testthat::expect_message(
    flags <- whep::check_series_jumps(one, value),
    "flagged"
  )
  testthat::expect_equal(nrow(flags), 1L)
  testthat::expect_equal(flags$year, 2002L)
  testthat::expect_equal(flags$ratio, 4)
})

testthat::test_that("input validation aborts on bad columns and bounds", {
  testthat::expect_error(
    whep::check_series_jumps(
      tibble::tibble(year = 2000L),
      value,
      verbose = FALSE
    ),
    "missing column"
  )
  testthat::expect_error(
    whep::check_series_jumps(
      .step_series(),
      value,
      .by = "category",
      ratio_bounds = c(1.6, 0.55),
      verbose = FALSE
    ),
    "ratio_bounds"
  )
})

# check_series_jumps: dropouts (whep#938) ---------------------------------

# Two items in one country: wheat runs 2018-2021, fodder stops after 2019
# (its rows simply end, the shape FAOSTAT fodder has from 2020). A second
# country's fodder falls to an explicit zero instead.
.dropout_panel <- function() {
  tibble::tribble(
    ~area_code, ~item,    ~year, ~value,
    1L,         "wheat",  2018L, 100,
    1L,         "wheat",  2019L, 100,
    1L,         "wheat",  2020L, 110,
    1L,         "wheat",  2021L, 110,
    1L,         "fodder", 2018L, 50,
    1L,         "fodder", 2019L, 50,
    2L,         "fodder", 2018L, 40,
    2L,         "fodder", 2019L, 40,
    2L,         "fodder", 2020L, 0,
    2L,         "fodder", 2021L, 0
  )
}

testthat::test_that("a term that stops is invisible by default", {
  # The published behaviour, and why whep#938 went unannounced: a series
  # that ends has no later pair, and a pair ending in zero is gated out.
  flags <- whep::check_series_jumps(
    .dropout_panel(),
    value,
    .by = c("area_code", "item"),
    verbose = FALSE
  )
  testthat::expect_equal(nrow(flags), 0L)
})

testthat::test_that("dropouts = TRUE flags a series that stops or hits 0", {
  flags <- whep::check_series_jumps(
    .dropout_panel(),
    value,
    .by = c("area_code", "item"),
    dropouts = TRUE,
    verbose = FALSE
  )

  # One flag per series, at the first year without it: 2020 -> 2021 is zero
  # to zero and is not a second step.
  testthat::expect_equal(nrow(flags), 2L)
  testthat::expect_equal(flags$area_code, c(1L, 2L))
  testthat::expect_equal(flags$item, c("fodder", "fodder"))
  testthat::expect_identical(flags$year, c(2020L, 2020L))
  testthat::expect_equal(flags$prev_value, c(50, 40))
  testthat::expect_equal(flags$value, c(0, 0))
  testthat::expect_equal(flags$ratio, c(0, 0))
})

testthat::test_that("a series running to the last year is not a dropout", {
  flags <- whep::check_series_jumps(
    dplyr::filter(.dropout_panel(), item == "wheat"),
    value,
    .by = c("area_code", "item"),
    dropouts = TRUE,
    verbose = FALSE
  )
  testthat::expect_equal(nrow(flags), 0L)
})

testthat::test_that("a mid-series gap is a dropout; its return is not", {
  gapped <- tibble::tibble(
    category = "fodder",
    year = c(2010L, 2011L, 2014L, 2015L),
    value = c(80, 80, 80, 80)
  )
  # The time grid is the years present anywhere in `data`, so give the
  # missing years a row in another series.
  panel <- dplyr::bind_rows(
    gapped,
    tibble::tibble(category = "wheat", year = 2010:2015, value = 100)
  )
  flags <- whep::check_series_jumps(
    panel,
    value,
    .by = "category",
    dropouts = TRUE,
    verbose = FALSE
  )
  # 2011 -> 2012 falls to nothing; 2013 -> 2014 is an onset from zero, which
  # the min_value gate keeps quiet exactly as it does without dropouts.
  testthat::expect_identical(flags$year, 2012L)
  testthat::expect_equal(flags$ratio, 0)
})

testthat::test_that("a documented dropout can be allowlisted", {
  allow <- tibble::tibble(area_code = 1L, item = "fodder", year = 2020L)
  flags <- whep::check_series_jumps(
    .dropout_panel(),
    value,
    .by = c("area_code", "item"),
    dropouts = TRUE,
    allowlist = allow,
    verbose = FALSE
  )
  testthat::expect_equal(flags$allowlisted, c(TRUE, FALSE))
})

testthat::test_that("a fall to a value below min_value is still gated", {
  # dropouts adds zero, and only zero: a fall to 0.001 under min_value = 0.01
  # stays a near-zero value the gate is there to ignore.
  tiny <- tibble::tibble(
    category = "fodder",
    year = 2000:2001,
    value = c(50, 0.001)
  )
  flags <- whep::check_series_jumps(
    tiny,
    value,
    .by = "category",
    min_value = 0.01,
    dropouts = TRUE,
    verbose = FALSE
  )
  testthat::expect_equal(nrow(flags), 0L)
})

testthat::test_that("an ungrouped series that stops early is flagged", {
  # With no `.by` the whole table is one series, so it can only stop when a
  # later year is present with no value, i.e. an explicit NA is not a stop.
  one <- tibble::tibble(year = 2000:2002, value = c(10, 10, 0))
  flags <- whep::check_series_jumps(
    one,
    value,
    dropouts = TRUE,
    verbose = FALSE
  )
  testthat::expect_identical(flags$year, 2002L)
})

testthat::test_that("a character dropouts scopes the panel to that group", {
  # Country 2's fodder runs to 2019 and the country's own panel ends there:
  # with the whole-table panel it stops at 2020; scoped to area_code it does
  # not stop at all. Country 1's fodder stops while country 1 goes on.
  panel <- dplyr::filter(.dropout_panel(), !(area_code == 2L & year >= 2020L))
  whole <- whep::check_series_jumps(
    panel,
    value,
    .by = c("area_code", "item"),
    dropouts = TRUE,
    verbose = FALSE
  )
  testthat::expect_equal(whole$area_code, c(1L, 2L))

  scoped <- whep::check_series_jumps(
    panel,
    value,
    .by = c("area_code", "item"),
    dropouts = "area_code",
    verbose = FALSE
  )
  testthat::expect_equal(scoped$area_code, 1L)
  testthat::expect_identical(scoped$year, 2020L)
})

testthat::test_that("a dropouts column outside .by is refused", {
  testthat::expect_error(
    whep::check_series_jumps(
      .dropout_panel(),
      value,
      .by = "item",
      dropouts = "area_code",
      verbose = FALSE
    ),
    "not in"
  )
})

testthat::test_that("dropouts must be TRUE, FALSE or column names", {
  testthat::expect_error(
    whep::check_series_jumps(
      .step_series(),
      value,
      .by = "category",
      dropouts = NA,
      verbose = FALSE
    ),
    "dropouts"
  )
})

testthat::test_that("check_series_jumps handles empty, NA keys, dt immutability, and access", {
  emp <- tibble::tibble(
    category = character(),
    year = integer(),
    value = double()
  )
  out_emp <- whep::check_series_jumps(
    emp,
    value,
    .by = "category",
    dropouts = TRUE,
    verbose = FALSE
  )
  testthat::expect_identical(nrow(out_emp), 0L)
  testthat::expect_null(attr(out_emp, ".internal.selfref"))

  # NA group key and NA time value do not crash, keep caller immutable,
  # and still detect genuine dropouts in valid years of the series with NA time
  na_tbl <- tibble::tibble(
    category = c("a", "a", NA_character_, NA_character_, "b", "b"),
    year = c(2000L, 2001L, 2000L, 2001L, 2000L, NA_integer_),
    value = c(100, 300, 100, 300, 100, 300)
  )
  snap_na <- serialize(na_tbl, NULL)
  out_na <- whep::check_series_jumps(
    na_tbl,
    value,
    .by = "category",
    dropouts = TRUE,
    verbose = FALSE
  )
  testthat::expect_identical(serialize(na_tbl, NULL), snap_na)
  testthat::expect_identical(nrow(out_na), 3L)
  b_row <- dplyr::filter(out_na, .data$category == "b")
  testthat::expect_identical(b_row$year, 2001L)
  testthat::expect_equal(b_row$ratio, 0)
  testthat::expect_null(attr(out_na, ".internal.selfref"))

  # Caller data.table immutability & output isolation
  dt_in <- data.table::as.data.table(.dropout_panel())
  snap_dt <- serialize(dt_in, NULL)
  out_dt <- whep::check_series_jumps(
    dt_in,
    value,
    .by = c("area_code", "item"),
    dropouts = "area_code",
    verbose = FALSE
  )
  testthat::expect_identical(serialize(dt_in, NULL), snap_dt)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  snap_out <- serialize(out_dt, NULL)
  data.table::setorderv(dt_in, "value")
  testthat::expect_identical(serialize(out_dt, NULL), snap_out)

  # Restricted provenance propagation (both flagged and zero-row paths)
  r_in <- whep::whep_carry_access(
    .step_series(),
    tibble::tibble(data_access = "restricted")
  )
  r_flagged <- whep::check_series_jumps(
    r_in,
    value,
    .by = "category",
    verbose = FALSE
  )
  r_empty <- whep::check_series_jumps(
    r_in[1L, ],
    value,
    .by = "category",
    verbose = FALSE
  )
  testthat::expect_s3_class(r_flagged, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(r_flagged), "restricted")
  testthat::expect_s3_class(r_empty, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(r_empty), "restricted")
})

testthat::test_that("jump detection satisfies symmetry, scale, monotonicity, and boundary invariants", {
  # Strictly positive multi-series panel with both upward and downward jumps
  panel <- tibble::tribble(
    ~category, ~year, ~value,
    "a",       2000L, 100,
    "a",       2001L, 100,
    "a",       2002L, 250,
    "a",       2003L, 240,
    "a",       2004L, 60,
    "b",       2000L, 50,
    "b",       2001L, 15,
    "b",       2002L, 18,
    "b",       2003L, 45
  )

  # Reciprocal symmetry: 1 / v with reciprocal bounds c(1 / hi, 1 / lo)
  lo <- 0.55
  hi <- 1.6
  fwd <- whep::check_series_jumps(
    panel,
    value,
    .by = "category",
    ratio_bounds = c(lo, hi),
    verbose = FALSE
  )
  inv_panel <- dplyr::mutate(panel, value = 1 / .data$value)
  inv_flags <- whep::check_series_jumps(
    inv_panel,
    value,
    .by = "category",
    ratio_bounds = c(1 / hi, 1 / lo),
    verbose = FALSE
  )
  testthat::expect_identical(inv_flags$category, fwd$category)
  testthat::expect_identical(inv_flags$year, fwd$year)
  testthat::expect_equal(inv_flags$ratio, 1 / fwd$ratio)

  # Scale invariance: multiplying values and min_value by k > 0 preserves flags
  scale_k <- 17.5
  scaled <- whep::check_series_jumps(
    dplyr::mutate(panel, value = .data$value * scale_k),
    value,
    .by = "category",
    ratio_bounds = c(lo, hi),
    min_value = 10 * scale_k,
    verbose = FALSE
  )
  unscaled <- whep::check_series_jumps(
    panel,
    value,
    .by = "category",
    ratio_bounds = c(lo, hi),
    min_value = 10,
    verbose = FALSE
  )
  testthat::expect_identical(scaled$category, unscaled$category)
  testthat::expect_identical(scaled$year, unscaled$year)
  testthat::expect_equal(scaled$ratio, unscaled$ratio)
  testthat::expect_equal(scaled$prev_value, unscaled$prev_value * scale_k)
  testthat::expect_equal(scaled$value, unscaled$value * scale_k)

  # Band-width monotonicity: wider bounds -> subset of flags
  wide <- whep::check_series_jumps(
    panel,
    value,
    .by = "category",
    ratio_bounds = c(0.2, 5.0),
    verbose = FALSE
  )
  tight <- whep::check_series_jumps(
    panel,
    value,
    .by = "category",
    ratio_bounds = c(0.9, 1.1),
    verbose = FALSE
  )
  key_of <- function(df) paste(df$category, df$year, sep = ":")
  testthat::expect_true(all(key_of(wide) %in% key_of(fwd)))
  testthat::expect_true(all(key_of(fwd) %in% key_of(tight)))

  # min_value monotonicity: higher min_value -> subset of flags
  m_low <- whep::check_series_jumps(
    panel,
    value,
    .by = "category",
    min_value = 0,
    verbose = FALSE
  )
  m_mid <- whep::check_series_jumps(
    panel,
    value,
    .by = "category",
    min_value = 20,
    verbose = FALSE
  )
  m_hi <- whep::check_series_jumps(
    panel,
    value,
    .by = "category",
    min_value = 200,
    verbose = FALSE
  )
  testthat::expect_true(all(key_of(m_hi) %in% key_of(m_mid)))
  testthat::expect_true(all(key_of(m_mid) %in% key_of(m_low)))
  testthat::expect_lte(nrow(m_hi), nrow(m_mid))
  testthat::expect_lte(nrow(m_mid), nrow(m_low))

  # Closed band [lo, hi] and strict min_value > gate boundaries
  bnd <- tibble::tribble(
    ~category, ~year, ~value,
    "exact_lo", 2000L, 100,
    "exact_lo", 2001L, 55,
    "under_lo", 2000L, 100,
    "under_lo", 2001L, 54.99,
    "exact_hi", 2000L, 100,
    "exact_hi", 2001L, 160,
    "over_hi",  2000L, 100,
    "over_hi",  2001L, 160.01,
    "eq_min",   2000L, 10,
    "eq_min",   2001L, 50,
    "gt_min",   2000L, 10.01,
    "gt_min",   2001L, 50
  )
  bnd_flags <- whep::check_series_jumps(
    bnd,
    value,
    .by = "category",
    ratio_bounds = c(0.55, 1.6),
    min_value = 10,
    verbose = FALSE
  )
  testthat::expect_setequal(
    bnd_flags$category,
    c("under_lo", "over_hi", "gt_min")
  )

  # Row-order invariance and idempotency
  shuf <- whep::check_series_jumps(
    panel[rev(seq_len(nrow(panel))), ],
    value,
    .by = "category",
    verbose = FALSE
  )
  testthat::expect_identical(shuf, fwd)
  testthat::expect_identical(
    whep::check_series_jumps(
      panel,
      value,
      .by = "category",
      verbose = FALSE
    ),
    fwd
  )
})

testthat::test_that("gap-aware year diffs, dropouts precision, dates, and duplicates work", {
  # Non-contiguous panel years (2000, 2005, 2010): consecutive_only controls dropout
  sparse_p <- tibble::tribble(
    ~category, ~year, ~value,
    "wheat",   2000L, 100,
    "wheat",   2005L, 100,
    "wheat",   2010L, 100,
    "fodder",  2000L, 50
  )
  sp_consec <- whep::check_series_jumps(
    sparse_p,
    value,
    .by = "category",
    dropouts = TRUE,
    consecutive_only = TRUE,
    verbose = FALSE
  )
  sp_all <- whep::check_series_jumps(
    sparse_p,
    value,
    .by = "category",
    dropouts = TRUE,
    consecutive_only = FALSE,
    verbose = FALSE
  )
  testthat::expect_identical(nrow(sp_consec), 0L)
  testthat::expect_identical(nrow(sp_all), 1L)
  testthat::expect_identical(sp_all$year, 2005L)
  testthat::expect_equal(sp_all$prev_value, 50)
  testthat::expect_equal(sp_all$value, 0)
  testthat::expect_equal(sp_all$ratio, 0)

  # Single-row positive series in consecutive panel flags once; zero-row series does not
  one_pt <- tibble::tribble(
    ~category, ~year, ~value,
    "wheat",   2018L, 100,
    "wheat",   2019L, 100,
    "wheat",   2020L, 100,
    "pos_one", 2018L, 50,
    "zero_one", 2018L, 0,
    "na_mid",  2018L, 50,
    "na_mid",  2019L, NA_real_,
    "na_mid",  2020L, 50
  )
  one_flags <- whep::check_series_jumps(
    one_pt,
    value,
    .by = "category",
    dropouts = TRUE,
    verbose = FALSE
  )
  testthat::expect_identical(one_flags$category, "pos_one")
  testthat::expect_identical(one_flags$year, 2019L)

  # dropouts equal to full .by scopes each series to itself (explicit 0 only)
  full_by <- whep::check_series_jumps(
    .dropout_panel(),
    value,
    .by = c("area_code", "item"),
    dropouts = c("area_code", "item"),
    verbose = FALSE
  )
  testthat::expect_identical(full_by$area_code, 2L)
  testthat::expect_identical(full_by$year, 2020L)

  # Character dropouts with NA group value does not crash
  na_grp <- tibble::tribble(
    ~area_code,   ~item,    ~year, ~value,
    NA_integer_,  "wheat",  2018L, 100,
    NA_integer_,  "wheat",  2019L, 100,
    NA_integer_,  "fodder", 2018L, 50
  )
  na_grp_out <- whep::check_series_jumps(
    na_grp,
    value,
    .by = c("area_code", "item"),
    dropouts = "area_code",
    verbose = FALSE
  )
  testthat::expect_identical(nrow(na_grp_out), 1L)
  testthat::expect_true(is.na(na_grp_out$area_code))
  testthat::expect_identical(na_grp_out$year, 2019L)

  # Date time_col preserves Date class on both flagged and zero-row outputs
  date_df <- tibble::tibble(
    category = c("a", "a", "a", "b", "b"),
    day = c(
      as.Date("2020-01-01") + 0:2,
      as.Date("2020-01-01") + 0:1
    ),
    value = c(100, 100, 300, 50, 50)
  )
  d_flags <- whep::check_series_jumps(
    date_df,
    value,
    time_col = day,
    .by = "category",
    dropouts = TRUE,
    verbose = FALSE
  )
  testthat::expect_s3_class(d_flags$day, "Date")
  testthat::expect_identical(
    d_flags$day,
    as.Date(c("2020-01-03", "2020-01-03"))
  )
  d_empty <- whep::check_series_jumps(
    date_df[1L, ],
    value,
    time_col = day,
    .by = "category",
    verbose = FALSE
  )
  testthat::expect_s3_class(d_empty$day, "Date")

  # Negative values gated out; NaN skipped; duplicate last year emits 1 dropout
  dup_end <- tibble::tribble(
    ~category, ~year, ~value,
    "wheat",   2018L, 100,
    "wheat",   2019L, 100,
    "fodder",  2018L, 50,
    "fodder",  2018L, 50,
    "neg",     2018L, 50,
    "neg",     2019L, -20,
    "nan_s",   2018L, 50,
    "nan_s",   2019L, NaN
  )
  dup_flags <- whep::check_series_jumps(
    dup_end,
    value,
    .by = "category",
    dropouts = TRUE,
    verbose = FALSE
  )
  testthat::expect_identical(dup_flags$category, "fodder")
  testthat::expect_identical(dup_flags$year, 2019L)

  # Duplicate timestamps within a series: skipped if consecutive_only, scanned if FALSE
  dup_t <- tibble::tibble(
    category = "x",
    year = c(2000L, 2001L, 2001L, 2002L),
    value = c(100, 100, 300, 300)
  )
  testthat::expect_identical(
    nrow(whep::check_series_jumps(
      dup_t,
      value,
      .by = "category",
      consecutive_only = TRUE,
      verbose = FALSE
    )),
    0L
  )
  dup_all <- whep::check_series_jumps(
    dup_t,
    value,
    .by = "category",
    consecutive_only = FALSE,
    verbose = FALSE
  )
  testthat::expect_identical(dup_all$year, 2001L)
  testthat::expect_equal(dup_all$ratio, 3)
})

testthat::test_that("bands subsets, allowlist edges, verbose messages, validation, and provenance work", {
  # Bands keyed on strict subset of .by; partial match falls back to ratio_bounds;
  # duplicate keyed rows use last-row-wins semantics
  multi <- tibble::tribble(
    ~area_code, ~item,    ~year, ~value,
    1L,         "yield",  2000L, 100,
    1L,         "yield",  2001L, 180,
    1L,         "area",   2000L, 100,
    1L,         "area",   2001L, 180
  )
  sub_bands <- tibble::tribble(
    ~item,   ~lo, ~hi,
    "yield", 0.9, 1.1,
    "yield", 0.4, 2.5
  )
  sub_flags <- whep::check_series_jumps(
    multi,
    value,
    .by = c("area_code", "item"),
    bands = sub_bands,
    verbose = FALSE
  )
  testthat::expect_identical(sub_flags$item, "area")

  # 0-row keyed bands falls back cleanly to ratio_bounds
  empty_kb <- tibble::tibble(item = character(), lo = double(), hi = double())
  kb_flags <- whep::check_series_jumps(
    multi,
    value,
    .by = c("area_code", "item"),
    bands = empty_kb,
    verbose = FALSE
  )
  testthat::expect_identical(nrow(kb_flags), 2L)

  # Single-row keyless bands overrides global default on ungrouped series
  ung <- tibble::tibble(year = 2000L:2002L, value = c(100, 100, 180))
  kl_flags <- whep::check_series_jumps(
    ung,
    value,
    bands = tibble::tibble(lo = 0.4, hi = 2.5),
    verbose = FALSE
  )
  testthat::expect_identical(nrow(kl_flags), 0L)

  # Allowlist edge cases: 0-row, extra columns, duplicates, double-vs-int year
  allow_0 <- tibble::tibble(category = character(), year = integer())
  allow_dbl <- tibble::tibble(
    category = c("energy", "energy", "energy"),
    year = c(2003, 2003, 2005),
    reason = c("splice", "splice", "unused")
  )
  f0 <- whep::check_series_jumps(
    .step_series(),
    value,
    .by = "category",
    allowlist = allow_0,
    verbose = FALSE
  )
  fd <- whep::check_series_jumps(
    .step_series(),
    value,
    .by = "category",
    allowlist = allow_dbl,
    verbose = FALSE
  )
  testthat::expect_false(f0$allowlisted)
  testthat::expect_identical(nrow(fd), 1L)
  testthat::expect_true(fd$allowlisted)

  # Verbose messages for both 0-row success and allowlisted summary
  testthat::expect_message(
    whep::check_series_jumps(
      .step_series()[1L:2L, ],
      value,
      .by = "category",
      verbose = TRUE
    ),
    "no jumps outside"
  )
  testthat::expect_message(
    whep::check_series_jumps(
      .step_series(),
      value,
      .by = "category",
      allowlist = allow_dbl,
      verbose = TRUE
    ),
    "0 undocumented, 1 allowlisted"
  )

  # Inf transitions do not crash
  inf_df <- tibble::tibble(
    category = "x",
    year = 2000L:2003L,
    value = c(100, Inf, Inf, 100)
  )
  inf_flags <- whep::check_series_jumps(
    inf_df,
    value,
    .by = "category",
    verbose = FALSE
  )
  testthat::expect_identical(inf_flags$year, c(2001L, 2003L))

  # Restricted provenance propagates from bands and allowlist on flagged and 0-row
  r_bands <- whep::whep_carry_access(
    tibble::tibble(category = "energy", lo = 0.55, hi = 1.6),
    tibble::tibble(data_access = "restricted")
  )
  r_allow <- whep::whep_carry_access(
    tibble::tibble(category = "energy", year = 2003L),
    tibble::tibble(data_access = "restricted")
  )
  testthat::expect_identical(
    whep::whep_data_access(whep::check_series_jumps(
      .step_series(),
      value,
      .by = "category",
      bands = r_bands,
      verbose = FALSE
    )),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep::check_series_jumps(
      .step_series()[1L, ],
      value,
      .by = "category",
      bands = r_bands,
      verbose = FALSE
    )),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep::check_series_jumps(
      .step_series(),
      value,
      .by = "category",
      allowlist = r_allow,
      verbose = FALSE
    )),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep::check_series_jumps(
      .step_series()[1L, ],
      value,
      .by = "category",
      allowlist = r_allow,
      verbose = FALSE
    )),
    "restricted"
  )

  # Exhaustive input validation abort paths
  for (bad_rb in list(
    "bad",
    0.5,
    c(0.5, NA_real_),
    c(0, 1.6),
    c(-0.5, 1.6),
    c(1.0, 1.0)
  )) {
    testthat::expect_error(
      whep::check_series_jumps(
        .step_series(),
        value,
        .by = "category",
        ratio_bounds = bad_rb,
        verbose = FALSE
      ),
      "ratio_bounds"
    )
  }
  for (bad_mv in list(-1, NA_real_, Inf, c(0, 1), "0")) {
    testthat::expect_error(
      whep::check_series_jumps(
        .step_series(),
        value,
        .by = "category",
        min_value = bad_mv,
        verbose = FALSE
      ),
      "min_value"
    )
  }
  testthat::expect_error(
    whep::check_series_jumps(
      .step_series(),
      value,
      .by = "category",
      bands = tibble::tibble(category = "energy", lo = 0.5),
      verbose = FALSE
    ),
    "hi"
  )
  testthat::expect_error(
    whep::check_series_jumps(
      .step_series(),
      value,
      .by = "category",
      bands = tibble::tibble(extra = "x", lo = 0.5, hi = 2),
      verbose = FALSE
    ),
    "not in"
  )
  testthat::expect_error(
    whep::check_series_jumps(
      .step_series(),
      value,
      .by = "category",
      allowlist = tibble::tibble(category = "energy"),
      verbose = FALSE
    ),
    "year"
  )
  for (bad_dr in list(character(0L), c("category", NA_character_), 123)) {
    testthat::expect_error(
      whep::check_series_jumps(
        .step_series(),
        value,
        .by = "category",
        dropouts = bad_dr,
        verbose = FALSE
      ),
      "dropouts"
    )
  }
})

testthat::test_that("check_series_jumps fixes keyless bands, band validation, NA time dropouts, and arg checks", {
  # Bug 19: empty keyless bands falls back to ratio_bounds like 0-row keyed bands
  empty_kl <- tibble::tibble(lo = double(), hi = double())
  kl_grp <- whep::check_series_jumps(
    .step_series(),
    value,
    .by = "category",
    bands = empty_kl,
    verbose = FALSE
  )
  testthat::expect_identical(nrow(kl_grp), 1L)
  testthat::expect_identical(kl_grp$year, 2003L)

  ung <- tibble::tibble(year = 2000L:2002L, value = c(100, 100, 180))
  kl_ung <- whep::check_series_jumps(
    ung,
    value,
    bands = empty_kl,
    verbose = FALSE
  )
  testthat::expect_identical(nrow(kl_ung), 1L)

  # Bug 20: duplicate keyless bands rows use last-row-wins matching keyed bands
  dup_kl_wide_last <- tibble::tibble(lo = c(0.9, 0.4), hi = c(1.1, 2.5))
  dup_kl_tight_last <- tibble::tibble(lo = c(0.4, 0.9), hi = c(2.5, 1.1))
  testthat::expect_identical(
    nrow(whep::check_series_jumps(
      ung,
      value,
      bands = dup_kl_wide_last,
      verbose = FALSE
    )),
    0L
  )
  testthat::expect_identical(
    nrow(whep::check_series_jumps(
      ung,
      value,
      bands = dup_kl_tight_last,
      verbose = FALSE
    )),
    1L
  )

  # Bug 21: .validate_bands validates lo/hi types, finiteness, positivity, and lo < hi
  bad_bands <- list(
    list(lo = 0.5, hi = 2),
    tibble::tibble(lo = NA_real_, hi = 2),
    tibble::tibble(lo = 0.5, hi = NA_real_),
    tibble::tibble(lo = 2, hi = 1),
    tibble::tibble(lo = 1, hi = 1),
    tibble::tibble(lo = 0, hi = 2),
    tibble::tibble(lo = -0.5, hi = 2),
    tibble::tibble(lo = 0.5, hi = Inf),
    tibble::tibble(lo = NaN, hi = 2),
    tibble::tibble(lo = "0.5", hi = 2),
    tibble::tibble(lo = 0.5, hi = "2"),
    tibble::tibble(lo = character(), hi = double())
  )
  for (bb in bad_bands) {
    testthat::expect_error(
      whep::check_series_jumps(
        .step_series(),
        value,
        .by = "category",
        bands = bb,
        verbose = FALSE
      ),
      "bands"
    )
  }

  # Bug 22: single NA time_col row does not hide dropouts in valid years
  df_na_t <- tibble::tribble(
    ~category, ~year,       ~value,
    "wheat",   2018L,       100,
    "wheat",   2019L,       100,
    "wheat",   2020L,       100,
    "fodder",  2018L,       50,
    "fodder",  2019L,       50,
    "fodder",  NA_integer_, 50,
    "midgap",  2018L,       80,
    "midgap",  2020L,       80,
    "midgap",  NA_integer_, 80,
    "all_na",  NA_integer_, 50
  )
  fl_na_t <- whep::check_series_jumps(
    df_na_t,
    value,
    .by = "category",
    dropouts = TRUE,
    verbose = FALSE
  )
  testthat::expect_identical(fl_na_t$category, c("fodder", "midgap"))
  testthat::expect_identical(fl_na_t$year, c(2020L, 2019L))
  testthat::expect_equal(fl_na_t$ratio, c(0, 0))

  only_na_t <- tibble::tibble(
    category = c("a", "a"),
    year = c(NA_integer_, NA_integer_),
    value = c(100, 300)
  )
  testthat::expect_identical(
    nrow(whep::check_series_jumps(
      only_na_t,
      value,
      .by = "category",
      dropouts = TRUE,
      verbose = FALSE
    )),
    0L
  )

  # Bug 23: validate verbose/consecutive_only bools, reject .by == time_col, dedup .by
  for (bad_flag in list(NA, c(TRUE, FALSE), "yes", 1)) {
    testthat::expect_error(
      whep::check_series_jumps(
        .step_series(),
        value,
        .by = "category",
        verbose = bad_flag
      ),
      "verbose"
    )
    testthat::expect_error(
      whep::check_series_jumps(
        .step_series(),
        value,
        .by = "category",
        consecutive_only = bad_flag,
        verbose = FALSE
      ),
      "consecutive_only"
    )
  }
  testthat::expect_error(
    whep::check_series_jumps(
      .step_series(),
      value,
      .by = "year",
      verbose = FALSE
    ),
    "time_col"
  )
  testthat::expect_error(
    whep::check_series_jumps(
      .step_series(),
      value,
      .by = c("category", "year"),
      verbose = FALSE
    ),
    "time_col"
  )
  testthat::expect_error(
    whep::check_series_jumps(
      .step_series(),
      value,
      .by = NA_character_,
      verbose = FALSE
    ),
    "\\.by"
  )

  fl_dup_by <- whep::check_series_jumps(
    .step_series(),
    value,
    .by = c("category", "category"),
    verbose = FALSE
  )
  testthat::expect_identical(
    names(fl_dup_by),
    c("category", "year", "prev_value", "value", "ratio", "allowlisted")
  )
  testthat::expect_identical(nrow(fl_dup_by), 1L)

  fl_dup_empty <- whep::check_series_jumps(
    .step_series()[1L, ],
    value,
    .by = c("category", "category"),
    verbose = FALSE
  )
  testthat::expect_identical(
    names(fl_dup_empty),
    c("category", "year", "prev_value", "value", "ratio", "allowlisted")
  )
})
