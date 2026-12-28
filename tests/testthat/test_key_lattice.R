# The subject of this file is that an absent ROW is invisible to every check
# the package already has, and visible to this one.

testthat::test_that("a missing month is invisible to every na.rm choice", {
  short <- .lattice_month_fixture(n_cells = 1L, drop = 12L)

  # Nothing is NA, so no na.rm policy differs; the row count is a count of the
  # rows that came, which is exactly what it says; and the annual sum is a
  # perfectly ordinary number.
  testthat::expect_false(anyNA(short))
  testthat::expect_equal(
    sum(short$value, na.rm = TRUE),
    sum(short$value, na.rm = FALSE)
  )
  annual <- dplyr::summarise(short, total = sum(value), .by = c(lon, lat, year))
  testthat::expect_equal(nrow(annual), 1L)
  testthat::expect_true(is.finite(annual$total))

  # And the lattice check sees it.
  gaps <- whep::key_lattice_gaps(
    short,
    list(month = 1:12),
    .by = c("lon", "lat", "year")
  )
  testthat::expect_equal(nrow(gaps), 1L)
  testthat::expect_equal(gaps$month, 12L)
})

testthat::test_that("a complete lattice yields zero gaps of the right shape", {
  full <- .lattice_month_fixture(n_cells = 3L)
  gaps <- whep::key_lattice_gaps(
    full,
    list(month = 1:12),
    .by = c("lon", "lat", "year")
  )
  testthat::expect_equal(nrow(gaps), 0L)
  testthat::expect_named(gaps, c("lon", "lat", "year", "month"))
  testthat::expect_type(gaps$month, "integer")
})

testthat::test_that("only the incomplete groups are reported", {
  short <- .lattice_month_fixture(n_cells = 3L, drop = c(4L, 7L))
  gaps <- whep::key_lattice_gaps(
    short,
    list(month = 1:12),
    .by = c("lon", "lat", "year")
  )
  testthat::expect_equal(nrow(gaps), 2L)
  testthat::expect_setequal(gaps$month, c(4L, 7L))
  testthat::expect_equal(length(unique(gaps$lon)), 1L)
})

testthat::test_that("duplicate rows do not disguise a missing key", {
  short <- .lattice_month_fixture(n_cells = 1L, drop = 12L)
  doubled <- dplyr::bind_rows(short, short)
  # The row count is now 22, more than a complete year's twelve, so any
  # count-of-rows test would pass.
  testthat::expect_gt(nrow(doubled), 12L)
  gaps <- whep::key_lattice_gaps(
    doubled,
    list(month = 1:12),
    .by = c("lon", "lat", "year")
  )
  testthat::expect_equal(gaps$month, 12L)
})

testthat::test_that("a surplus key does not let the count fast path pass", {
  # Eleven expected months plus a thirteenth: twelve distinct keys, so the
  # scalar count identity would say "complete" if it were applied blindly.
  short <- .lattice_month_fixture(n_cells = 1L, drop = 7L) |>
    dplyr::bind_rows(tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      year = 2000L,
      month = 13L,
      value = 13
    ))
  testthat::expect_equal(dplyr::n_distinct(short$month), 12L)
  gaps <- whep::key_lattice_gaps(
    short,
    list(month = 1:12),
    .by = c("lon", "lat", "year")
  )
  testthat::expect_equal(gaps$month, 7L)
})

testthat::test_that("an ungrouped check treats the table as one group", {
  gaps <- whep::key_lattice_gaps(
    tibble::tibble(month = c(1:6, 8:12)),
    list(month = 1:12)
  )
  testthat::expect_equal(gaps$month, 7L)
})

testthat::test_that("a data frame expected set carries a per-year lattice", {
  # The expected key set varies along one of its own keys: 2000 admits two
  # areas and 2001 admits one. Expressed as a frame and not grouped on, which
  # a cross product cannot say.
  expected <- tibble::tribble(
    ~year, ~area_code,
    2000L, 11L,
    2000L, 21L,
    2001L, 11L
  )
  data <- tibble::tribble(
    ~year, ~area_code,
    2000L, 11L,
    2001L, 11L
  )
  gaps <- whep::key_lattice_gaps(data, expected)
  testthat::expect_equal(nrow(gaps), 1L)
  testthat::expect_equal(gaps$year, 2000L)
  testthat::expect_equal(gaps$area_code, 21L)
})

testthat::test_that("a rule may read the data before naming the lattice", {
  short <- .lattice_month_fixture(n_cells = 1L, drop = 12L)
  rule <- function(data) list(month = seq_len(max(data$month) + 1L))
  gaps <- whep::key_lattice_gaps(
    short,
    rule,
    .by = c("lon", "lat", "year")
  )
  testthat::expect_equal(gaps$month, 12L)
})

testthat::test_that("a non-contiguous expected set is honoured exactly", {
  # Only the two boundary months are required, which is what the soil-water
  # change term actually reads. A hole at month 7 is therefore not a gap.
  hole <- .lattice_month_fixture(n_cells = 1L, drop = 7L)
  testthat::expect_equal(
    nrow(whep::key_lattice_gaps(
      hole,
      list(month = c(1L, 12L)),
      .by = c("lon", "lat", "year")
    )),
    0L
  )
  no_december <- .lattice_month_fixture(n_cells = 1L, drop = 12L)
  testthat::expect_equal(
    whep::key_lattice_gaps(
      no_december,
      list(month = c(1L, 12L)),
      .by = c("lon", "lat", "year")
    )$month,
    12L
  )
})

testthat::test_that("max_gaps refuses to enumerate an absent input", {
  testthat::expect_error(
    whep::key_lattice_gaps(
      tibble::tibble(year = 2000L, month = 1L),
      list(month = 1:100),
      .by = "year",
      max_gaps = 10
    ),
    "more than"
  )
})

testthat::test_that("a bad expected set or column is refused by name", {
  short <- .lattice_month_fixture(n_cells = 1L, drop = 12L)
  testthat::expect_error(
    whep::key_lattice_gaps(short, list(1:12), .by = "year"),
    "named list"
  )
  testthat::expect_error(
    whep::key_lattice_gaps(short, list(quarter = 1:4), .by = "year"),
    "quarter"
  )
  testthat::expect_error(
    whep::key_lattice_gaps(short, list(month = 1:12), .by = 42),
    "character"
  )
  testthat::expect_error(
    whep::key_lattice_gaps(
      short,
      list(month = 1:12),
      .by = "year",
      max_gaps = c(1, 2)
    ),
    "single non-negative"
  )
  testthat::expect_error(
    whep::key_lattice_gaps(short, tibble::tibble(month = integer())),
    "empty key set"
  )
})

testthat::test_that("check_keys_complete aborts naming the missing keys", {
  short <- .lattice_month_fixture(n_cells = 1L, drop = 12L)
  expect_lattice_guard(
    # The annual sum is finite, non-negative and NA-free over eleven months.
    well_formed = {
      annual <- dplyr::summarise(short, total = sum(value), .by = year)
      nrow(annual) == 1L && is.finite(annual$total) && !anyNA(annual)
    },
    guard = whep::check_keys_complete(
      short,
      list(month = 1:12),
      .by = c("lon", "lat", "year")
    )
  )
  cnd <- rlang::catch_cnd(
    whep::check_keys_complete(
      short,
      list(month = 1:12),
      .by = c("lon", "lat", "year")
    ),
    classes = "error"
  )
  testthat::expect_s3_class(cnd, "whep_absent_input")
  testthat::expect_equal(cnd$missing$month, 12L)
  testthat::expect_match(conditionMessage(cnd), "month=12")
})

testthat::test_that("check_keys_complete warns and returns data unchanged", {
  short <- .lattice_month_fixture(n_cells = 1L, drop = 12L)
  expect_lattice_guard(
    well_formed = sum(short$value) == sum(1:11),
    guard = whep::check_keys_complete(
      short,
      list(month = 1:12),
      .by = c("lon", "lat", "year"),
      action = "warn"
    ),
    condition = "warning"
  )
  returned <- suppressWarnings(
    whep::check_keys_complete(
      short,
      list(month = 1:12),
      .by = c("lon", "lat", "year"),
      action = "warn"
    )
  )
  testthat::expect_equal(returned, short)
})

testthat::test_that("a complete lattice is passed silently and unchanged", {
  full <- .lattice_month_fixture(n_cells = 2L)
  testthat::expect_silent(
    returned <- whep::check_keys_complete(
      full,
      list(month = 1:12),
      .by = c("lon", "lat", "year")
    )
  )
  testthat::expect_equal(returned, full)
})

testthat::test_that("an unknown action is rejected", {
  full <- .lattice_month_fixture(n_cells = 1L)
  testthat::expect_error(
    whep::check_keys_complete(
      full,
      list(month = 1:12),
      .by = "year",
      action = "drop"
    ),
    class = "rlang_error"
  )
})

testthat::test_that("caller details are interpolated in the caller's frame", {
  # A `details` bullet naming a caller local must resolve to that local. Before
  # this was fixed, `{var}` reached cli in the wrong environment, found
  # stats::var and died pasting a closure -- which would have turned every
  # guard at every wired site into a crash with an unrelated message.
  short <- .lattice_month_fixture(n_cells = 1L, drop = 12L)
  caller_local <- "mseepage"
  cnd <- rlang::catch_cnd(
    whep::check_keys_complete(
      short,
      list(month = 1:12),
      .by = c("lon", "lat", "year"),
      details = c(i = "The source was {.field {caller_local}}.")
    ),
    classes = "error"
  )
  testthat::expect_s3_class(cnd, "whep_incomplete_lattice")
  testthat::expect_match(conditionMessage(cnd), "mseepage")
})

testthat::test_that("the count fast path settles a complete lattice", {
  # The fast path never builds the lattice, so it never reaches
  # .lattice_distinct_keys(). Mocking that to abort is a positive test that
  # stage 1 alone answered -- the assertion the cost claim rests on.
  full <- .lattice_month_fixture(n_cells = 4L)
  testthat::local_mocked_bindings(
    .lattice_distinct_keys = function(...) {
      cli::cli_abort("the enumerating path was reached")
    }
  )
  testthat::expect_equal(
    nrow(whep::key_lattice_gaps(
      full,
      list(month = 1:12),
      .by = c("lon", "lat", "year")
    )),
    0L
  )
})

testthat::test_that("narrowing to the asserted keys keeps the fast path", {
  # An expected set smaller than the observed vocabulary defeats the count
  # identity, so the caller must narrow first. Both halves are asserted here,
  # because the second is the wiring rule the cost claim depends on.
  full <- .lattice_month_fixture(n_cells = 4L)
  narrowed <- dplyr::filter(full, month %in% c(1L, 12L))
  state <- new.env(parent = emptyenv())
  state$reached <- FALSE
  testthat::local_mocked_bindings(
    .lattice_distinct_keys = function(data, key_cols, by_cols) {
      state$reached <- TRUE
      dplyr::distinct(data[c(by_cols, key_cols)])
    }
  )
  whep::key_lattice_gaps(
    full,
    list(month = c(1L, 12L)),
    .by = c("lon", "lat", "year")
  )
  testthat::expect_true(state$reached)

  state$reached <- FALSE
  whep::key_lattice_gaps(
    narrowed,
    list(month = c(1L, 12L)),
    .by = c("lon", "lat", "year")
  )
  testthat::expect_false(state$reached)
})

testthat::test_that("groups with zero in-lattice keys are reported as missing", {
  surplus_only <- tibble::tibble(
    year = c(rep(2000L, 12L), 2001L),
    month = c(1:12, 13L)
  )
  gaps_surplus <- whep::key_lattice_gaps(
    surplus_only,
    list(month = 1:12),
    .by = "year"
  )
  testthat::expect_equal(nrow(gaps_surplus), 12L)
  testthat::expect_identical(unique(gaps_surplus$year), 2001L)
  testthat::expect_identical(gaps_surplus$month, 1:12)
  testthat::expect_error(
    whep::check_keys_complete(surplus_only, list(month = 1:12), .by = "year"),
    class = "whep_incomplete_lattice"
  )

  na_only <- tibble::tibble(
    year = c(rep(2000L, 12L), 2001L),
    month = c(1:12, NA_integer_)
  )
  gaps_na <- whep::key_lattice_gaps(na_only, list(month = 1:12), .by = "year")
  testthat::expect_equal(nrow(gaps_na), 12L)
  testthat::expect_identical(unique(gaps_na$year), 2001L)
  testthat::expect_identical(gaps_na$month, 1:12)
  testthat::expect_error(
    whep::check_keys_complete(na_only, list(month = 1:12), .by = "year"),
    class = "whep_incomplete_lattice"
  )

  mid_only <- tibble::tibble(
    year = c(rep(2000L, 12L), rep(2001L, 10L)),
    month = c(1:12, 2:11)
  )
  gaps_mid <- whep::key_lattice_gaps(
    mid_only,
    list(month = c(1L, 12L)),
    .by = "year"
  )
  testthat::expect_equal(nrow(gaps_mid), 2L)
  testthat::expect_identical(gaps_mid$year, c(2001L, 2001L))
  testthat::expect_identical(gaps_mid$month, c(1L, 12L))
})

testthat::test_that("count fast path does not overflow 32-bit integers", {
  # 50,000 x 50,000 = 2.5e9 > .Machine$integer.max (2,147,483,647).
  wide <- tibble::tibble(group = seq_len(50000L), key = 1L)
  testthat::expect_no_warning(
    testthat::expect_error(
      whep::key_lattice_gaps(
        wide,
        list(key = seq_len(50000L)),
        .by = "group",
        max_gaps = 10
      ),
      "more than"
    )
  )
})

testthat::test_that("overlapping .by and expected columns are refused cleanly", {
  data <- tibble::tibble(year = 2000L, month = 1:12)
  testthat::expect_error(
    whep::key_lattice_gaps(data, list(month = 1:12), .by = "month"),
    "both"
  )
  testthat::expect_error(
    whep::key_lattice_gaps(data, list(month = 1:12), .by = NA_character_),
    "character"
  )
  testthat::expect_error(
    whep::key_lattice_gaps(
      data,
      list(month = 1:12),
      .by = "year",
      max_gaps = NA_real_
    ),
    "single non-negative"
  )
})

testthat::test_that("a complete group carrying a surplus key still yields zero gaps", {
  extra <- tibble::tibble(year = 2000L, month = 1:13)
  gaps <- whep::key_lattice_gaps(extra, list(month = 1:12), .by = "year")
  testthat::expect_equal(nrow(gaps), 0L)
  testthat::expect_named(gaps, c("year", "month"))
})

testthat::test_that("key_lattice_gaps handles multi-column expected, mixed types, and restricted provenance", {
  # Multi-column expected with .by (non-cross-product) + missing key.
  exp_multi <- tibble::tribble(
    ~season, ~month,
    "winter", 1L,
    "winter", 2L,
    "summer", 7L
  )
  obs_multi <- tibble::tribble(
    ~year, ~season, ~month,
    2000L, "winter", 1L,
    2000L, "winter", 2L,
    2000L, "summer", 7L,
    2001L, "winter", 1L,
    2001L, "summer", 7L
  )
  gaps_m <- whep::key_lattice_gaps(obs_multi, exp_multi, .by = "year")
  testthat::expect_null(attr(gaps_m, ".internal.selfref"))
  testthat::expect_equal(nrow(gaps_m), 1L)
  testthat::expect_identical(gaps_m$year, 2001L)
  testthat::expect_identical(gaps_m$season, "winter")
  testthat::expect_identical(gaps_m$month, 2L)

  # Mixed integer/double key types fall back cleanly to dplyr parity.
  obs_dbl <- tibble::tibble(year = c(2000L, 2000L), month = c(1, 2))
  gaps_mix <- whep::key_lattice_gaps(obs_dbl, list(month = 1:3), .by = "year")
  testthat::expect_equal(gaps_mix$month, 3)

  # Restricted provenance is preserved across both complete and incomplete paths.
  tag <- whep::whep_carry_access(
    tibble::tibble(x = 1, data_access = "restricted")
  )
  r_obs <- whep::whep_carry_access(obs_multi, tag)
  r_gaps <- whep::key_lattice_gaps(r_obs, exp_multi, .by = "year")
  testthat::expect_true(inherits(r_gaps, "whep_restricted_tbl"))

  r_full <- whep::whep_carry_access(
    tibble::tibble(year = 2000L, month = 1:12),
    tag
  )
  r_none <- whep::key_lattice_gaps(r_full, list(month = 1:12), .by = "year")
  testthat::expect_true(inherits(r_none, "whep_restricted_tbl"))
  testthat::expect_equal(nrow(r_none), 0L)

  # Restricted provenance on `expected` alone also propagates to gaps output.
  r_exp <- whep::whep_carry_access(tibble::tibble(month = 1:3), tag)
  pub_full <- tibble::tibble(year = 2000L, month = 1:3)
  pub_miss <- tibble::tibble(year = 2000L, month = 1:2)
  testthat::expect_identical(
    whep::whep_data_access(
      whep::key_lattice_gaps(pub_full, r_exp, .by = "year")
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep::key_lattice_gaps(pub_miss, r_exp, .by = "year")
    ),
    "restricted"
  )
})

testthat::test_that("zero-row data behaves consistently for grouped vs ungrouped lattices", {
  empty_tbl <- tibble::tibble(year = integer(), month = integer())

  # Grouped: no groups present -> zero gaps with exact column schema & types.
  g_cross <- whep::key_lattice_gaps(
    empty_tbl,
    list(month = 1:3),
    .by = "year"
  )
  testthat::expect_equal(nrow(g_cross), 0L)
  testthat::expect_named(g_cross, c("year", "month"))
  testthat::expect_type(g_cross$year, "integer")
  testthat::expect_type(g_cross$month, "integer")

  # Non-cross-product expected on 0-row grouped data hits Stage 3 dt empty arm.
  empty_multi <- tibble::tibble(
    year = integer(),
    season = character(),
    month = integer()
  )
  exp_non_cross <- tibble::tribble(
    ~season,  ~month,
    "winter", 1L,
    "summer", 7L
  )
  g_non_cross <- whep::key_lattice_gaps(
    empty_multi,
    exp_non_cross,
    .by = "year"
  )
  testthat::expect_equal(nrow(g_non_cross), 0L)
  testthat::expect_named(g_non_cross, c("year", "season", "month"))

  # Ungrouped: whole table is one group -> all expected keys are missing.
  g_ungrouped <- whep::key_lattice_gaps(empty_tbl, list(month = 1:3))
  testthat::expect_identical(g_ungrouped$month, 1:3)

  # Ungrouped max_gaps guard fires on 0-row data.
  testthat::expect_error(
    whep::key_lattice_gaps(empty_tbl, list(month = 1:5), max_gaps = 2),
    "more than"
  )
})

testthat::test_that("Date, character, logical, and NA keys follow lattice invariants", {
  # Date keys on the data.table fast path (complete and incomplete).
  dates <- as.Date(c("2020-01-01", "2020-02-01", "2020-03-01"))
  dt_full <- tibble::tibble(g = "a", dt = dates)
  dt_miss <- tibble::tibble(g = "a", dt = dates[c(1L, 3L)])
  testthat::expect_equal(
    nrow(whep::key_lattice_gaps(dt_full, list(dt = dates), .by = "g")),
    0L
  )
  g_dt <- whep::key_lattice_gaps(dt_miss, list(dt = dates), .by = "g")
  testthat::expect_s3_class(g_dt$dt, "Date")
  testthat::expect_identical(g_dt$dt, as.Date("2020-02-01"))

  # Single-column character key exercises chmatch in Stage 1 and Stage 3.
  ch_tbl <- tibble::tribble(
    ~year, ~polity,
    2000L, "ESP",
    2000L, "FRA",
    2001L, "ESP",
    2001L, "SURPLUS"
  )
  g_ch <- whep::key_lattice_gaps(
    ch_tbl,
    list(polity = c("ESP", "FRA")),
    .by = "year"
  )
  testthat::expect_identical(g_ch$year, 2001L)
  testthat::expect_identical(g_ch$polity, "FRA")

  # Character NA in observed when not in expected defeats Stage 1 fast path.
  ch_na <- tibble::tibble(g = c("x", "x"), k = c("a", NA_character_))
  g_ch_na <- whep::key_lattice_gaps(ch_na, list(k = c("a", "b")), .by = "g")
  testthat::expect_identical(g_ch_na$k, "b")

  # Logical keys.
  lg_tbl <- tibble::tibble(g = c(1L, 1L, 2L), flag = c(TRUE, FALSE, TRUE))
  g_lg <- whep::key_lattice_gaps(
    lg_tbl,
    list(flag = c(FALSE, TRUE)),
    .by = "g"
  )
  testthat::expect_identical(g_lg$g, 2L)
  testthat::expect_identical(g_lg$flag, FALSE)

  # NA in .by column behaves as its own group; NA in expected is matched.
  na_by <- tibble::tibble(
    year = c(2000L, 2000L, NA_integer_),
    month = c(1L, 2L, 1L)
  )
  g_na_by <- whep::key_lattice_gaps(na_by, list(month = 1:2), .by = "year")
  testthat::expect_equal(nrow(g_na_by), 1L)
  testthat::expect_true(is.na(g_na_by$year))
  testthat::expect_identical(g_na_by$month, 2L)

  na_exp <- tibble::tibble(
    g = c("x", "x", "y"),
    k = c("a", NA_character_, "a")
  )
  g_na_exp <- whep::key_lattice_gaps(
    na_exp,
    list(k = c("a", NA_character_)),
    .by = "g"
  )
  testthat::expect_identical(g_na_exp$g, "y")
  testthat::expect_true(is.na(g_na_exp$k))
})

testthat::test_that("non-atomic factor and POSIXct columns match dplyr fallback parity", {
  # Factor key forces .lattice_can_use_dt() == FALSE across grouped & ungrouped.
  f_obs <- tibble::tibble(
    year = factor(c("2000", "2000", "2000", "2001", "2001")),
    qtr = factor(c("Q1", "Q2", "Q3", "Q1", "Q4"))
  )
  # Complete with surplus key (Q3) under grouped dplyr fallback -> 0 gaps.
  f_full <- tibble::tibble(
    year = factor(c("2000", "2000", "2000")),
    qtr = factor(c("Q1", "Q2", "Q3"))
  )
  g_f_full <- whep::key_lattice_gaps(
    f_full,
    list(qtr = factor(c("Q1", "Q2"))),
    .by = "year"
  )
  testthat::expect_equal(nrow(g_f_full), 0L)
  testthat::expect_named(g_f_full, c("year", "qtr"))

  # Incomplete grouped factor (year 2001 missing Q2, carries surplus Q4).
  g_f_inc <- whep::key_lattice_gaps(
    f_obs,
    list(qtr = factor(c("Q1", "Q2"))),
    .by = "year"
  )
  testthat::expect_equal(nrow(g_f_inc), 1L)
  testthat::expect_equal(as.character(g_f_inc$year), "2001")
  testthat::expect_equal(as.character(g_f_inc$qtr), "Q2")

  # Ungrouped factor incomplete + max_gaps abort on dplyr anti_join path.
  g_f_ung <- whep::key_lattice_gaps(
    tibble::tibble(qtr = factor("Q1")),
    list(qtr = factor(c("Q1", "Q2", "Q3")))
  )
  testthat::expect_equal(as.character(g_f_ung$qtr), c("Q2", "Q3"))
  testthat::expect_error(
    whep::key_lattice_gaps(
      tibble::tibble(qtr = factor("Q1")),
      list(qtr = factor(c("Q1", "Q2", "Q3"))),
      max_gaps = 1
    ),
    "more than"
  )
  testthat::expect_error(
    whep::key_lattice_gaps(
      f_obs,
      list(qtr = factor(c("Q1", "Q2", "Q3", "Q4"))),
      .by = "year",
      max_gaps = 1
    ),
    "more than"
  )

  # POSIXct timestamp keys.
  ts <- as.POSIXct(
    c("2020-01-01 00:00:00", "2020-01-02 00:00:00", "2020-01-03 00:00:00"),
    tz = "UTC"
  )
  g_ts <- whep::key_lattice_gaps(
    tibble::tibble(g = "a", stamp = ts[c(1L, 3L)]),
    list(stamp = ts),
    .by = "g"
  )
  testthat::expect_equal(g_ts$stamp, ts[[2L]])
})

testthat::test_that("multi-key grid union invariant, deduplication, and dynamic frame rules hold", {
  # Exact partition invariant: (observed in-lattice distinct) U gaps == groups x wanted.
  wanted_list <- list(quarter = 1:4, metric = c("a", "b"))
  full_grid <- tidyr::expand_grid(
    polity = c("ESP", "FRA", "DEU"),
    quarter = 1:4,
    metric = c("a", "b")
  )
  drop_idx <- c(2L, 7L, 14L, 19L, 24L)
  partial <- full_grid[-drop_idx, ]

  gaps <- whep::key_lattice_gaps(partial, wanted_list, .by = "polity")
  expected_gaps <- dplyr::arrange(
    full_grid[drop_idx, ],
    .data$polity,
    .data$quarter,
    .data$metric
  )
  testthat::expect_identical(gaps, expected_gaps)

  rebuilt <- dplyr::bind_rows(partial, gaps) |>
    dplyr::arrange(.data$polity, .data$quarter, .data$metric)
  testthat::expect_identical(
    rebuilt,
    dplyr::arrange(full_grid, .data$polity, .data$quarter, .data$metric)
  )

  # Duplicate expected rows/values and duplicate .by names deduplicate cleanly.
  dup_exp <- tibble::tribble(
    ~quarter, ~metric,
    1L,       "a",
    1L,       "a",
    2L,       "b"
  )
  obs_dup <- tibble::tribble(
    ~polity, ~quarter, ~metric,
    "ESP",   1L,       "a"
  )
  g_dup <- whep::key_lattice_gaps(
    obs_dup,
    dup_exp,
    .by = c("polity", "polity")
  )
  testthat::expect_equal(nrow(g_dup), 1L)
  testthat::expect_identical(g_dup$quarter, 2L)
  testthat::expect_identical(g_dup$metric, "b")

  # Function returning a data frame of contiguous year span.
  span_df <- tibble::tibble(year = c(2000L, 2002L, 2003L))
  span_rule <- function(d) {
    tibble::tibble(year = seq.int(min(d$year), max(d$year)))
  }
  g_span <- whep::key_lattice_gaps(span_df, span_rule)
  testthat::expect_identical(g_span$year, 2001L)
})

testthat::test_that("key_lattice_gaps and check_keys_complete validate boundaries and signal truncation", {
  short <- .lattice_month_fixture(n_cells = 1L, drop = 4:12)

  # More than 6 missing keys -> message displays first 6 plus "and 3 more",
  # and cnd$missing holds all 9 missing rows on both abort and warn.
  caller_src <- "cru_precip"
  err_cnd <- rlang::catch_cnd(
    whep::check_keys_complete(
      short,
      list(month = 1:12),
      .by = c("lon", "lat", "year"),
      action = "abort",
      details = c(i = "Source: {.field {caller_src}}.")
    ),
    classes = "error"
  )
  testthat::expect_s3_class(err_cnd, "whep_incomplete_lattice")
  testthat::expect_s3_class(err_cnd, "whep_absent_input")
  testthat::expect_equal(nrow(err_cnd$missing), 9L)
  testthat::expect_match(conditionMessage(err_cnd), "and 3 more")
  testthat::expect_match(conditionMessage(err_cnd), "cru_precip")

  # Warning path also interpolates caller details, attaches missing, and
  # returns data invisibly with custom attributes and restricted class intact.
  attr(short, "custom_meta") <- "preserve_me"
  r_short <- whep::whep_carry_access(
    short,
    tibble::tibble(data_access = "restricted")
  )
  warn_env <- new.env(parent = emptyenv())
  res_vis <- withCallingHandlers(
    withVisible(
      whep::check_keys_complete(
        r_short,
        list(month = 1:12),
        .by = c("lon", "lat", "year"),
        action = "warn",
        details = c(i = "Source: {.field {caller_src}}.")
      )
    ),
    warning = function(w) {
      warn_env$cnd <- w
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_false(res_vis$visible)
  testthat::expect_s3_class(warn_env$cnd, "whep_incomplete_lattice")
  testthat::expect_s3_class(warn_env$cnd, "whep_absent_input")
  testthat::expect_equal(nrow(warn_env$cnd$missing), 9L)
  testthat::expect_match(conditionMessage(warn_env$cnd), "and 3 more")
  testthat::expect_match(conditionMessage(warn_env$cnd), "cru_precip")
  testthat::expect_identical(attr(res_vis$value, "custom_meta"), "preserve_me")
  testthat::expect_identical(
    whep::whep_data_access(res_vis$value),
    "restricted"
  )

  # Boundary max_gaps = 0 allows complete lattice and aborts on 1 gap.
  full <- .lattice_month_fixture(n_cells = 1L)
  testthat::expect_equal(
    nrow(whep::key_lattice_gaps(
      full,
      list(month = 1:12),
      .by = "year",
      max_gaps = 0
    )),
    0L
  )
  testthat::expect_error(
    whep::key_lattice_gaps(
      .lattice_month_fixture(n_cells = 1L, drop = 12L),
      list(month = 1:12),
      .by = "year",
      max_gaps = 0
    ),
    "more than"
  )

  # Additional argument validation branches.
  testthat::expect_error(
    whep::key_lattice_gaps(full, list(month = 1:12), .by = "missing_by"),
    "missing_by"
  )
  testthat::expect_error(
    whep::key_lattice_gaps(full, list(), .by = "year"),
    "named list"
  )
  testthat::expect_error(
    whep::key_lattice_gaps(full, list(month = 1:12, 1:2), .by = "year"),
    "named list"
  )
  testthat::expect_error(
    whep::key_lattice_gaps(full, function(d) 42L, .by = "year"),
    "named list"
  )
  testthat::expect_error(
    whep::key_lattice_gaps(
      full,
      list(month = 1:12),
      .by = "year",
      max_gaps = -1
    ),
    "single non-negative"
  )
  testthat::expect_error(
    whep::key_lattice_gaps(
      full,
      list(month = 1:12),
      .by = "year",
      max_gaps = "10"
    ),
    "single non-negative"
  )
})

testthat::test_that("key_lattice_gaps handles complete data.table inputs without mutating caller", {
  dt_full <- data.table::data.table(
    year = rep(c(2000L, 2001L), each = 12L),
    month = rep(1:12, times = 2L)
  )
  data.table::setkeyv(dt_full, c("year", "month"))
  snap_full <- serialize(dt_full, NULL)

  gaps_grp <- whep::key_lattice_gaps(dt_full, list(month = 1:12), .by = "year")
  testthat::expect_s3_class(gaps_grp, "tbl_df")
  testthat::expect_false(data.table::is.data.table(gaps_grp))
  testthat::expect_equal(nrow(gaps_grp), 0L)
  testthat::expect_named(gaps_grp, c("year", "month"))
  testthat::expect_type(gaps_grp$year, "integer")
  testthat::expect_type(gaps_grp$month, "integer")
  testthat::expect_null(attr(gaps_grp, ".internal.selfref"))
  testthat::expect_null(attr(gaps_grp, "sorted"))
  testthat::expect_null(attr(gaps_grp, "index"))
  testthat::expect_identical(serialize(dt_full, NULL), snap_full)

  # Complete ungrouped data.table also hits .lattice_no_gaps().
  dt_ung <- data.table::data.table(month = 1:12)
  gaps_ung <- whep::key_lattice_gaps(dt_ung, list(month = 1:12))
  testthat::expect_s3_class(gaps_ung, "tbl_df")
  testthat::expect_equal(nrow(gaps_ung), 0L)
  testthat::expect_named(gaps_ung, "month")
  testthat::expect_null(attr(gaps_ung, ".internal.selfref"))

  # Restricted provenance propagates from a restricted data.table.
  tag <- tibble::tibble(data_access = "restricted")
  r_dt <- whep::whep_carry_access(data.table::copy(dt_full), tag)
  r_gaps <- whep::key_lattice_gaps(r_dt, list(month = 1:12), .by = "year")
  testthat::expect_identical(whep::whep_data_access(r_gaps), "restricted")
  testthat::expect_true(inherits(r_gaps, "whep_restricted_tbl"))
  testthat::expect_null(attr(r_gaps, ".internal.selfref"))
})

testthat::test_that("key_lattice_gaps handles data.table inputs with factor and POSIXct columns", {
  dt_fac <- data.table::data.table(
    year = factor(c("2000", "2000", "2000", "2001", "2001")),
    qtr = factor(c("Q1", "Q2", "Q3", "Q1", "Q1"))
  )
  snap_fac <- serialize(dt_fac, NULL)

  gaps_inc <- whep::key_lattice_gaps(
    dt_fac,
    list(qtr = factor(c("Q1", "Q2"))),
    .by = "year"
  )
  testthat::expect_s3_class(gaps_inc, "tbl_df")
  testthat::expect_false(data.table::is.data.table(gaps_inc))
  testthat::expect_equal(nrow(gaps_inc), 1L)
  testthat::expect_equal(as.character(gaps_inc$year), "2001")
  testthat::expect_equal(as.character(gaps_inc$qtr), "Q2")
  testthat::expect_null(attr(gaps_inc, ".internal.selfref"))
  testthat::expect_identical(serialize(dt_fac, NULL), snap_fac)

  # Complete grouped factor data.table with surplus key reaches dplyr path too.
  dt_fac_full <- data.table::data.table(
    year = factor(c("2000", "2000", "2000")),
    qtr = factor(c("Q1", "Q2", "Q3"))
  )
  gaps_full <- whep::key_lattice_gaps(
    dt_fac_full,
    list(qtr = factor(c("Q1", "Q2"))),
    .by = "year"
  )
  testthat::expect_s3_class(gaps_full, "tbl_df")
  testthat::expect_equal(nrow(gaps_full), 0L)
  testthat::expect_named(gaps_full, c("year", "qtr"))
  testthat::expect_identical(levels(gaps_full$year), levels(dt_fac_full$year))

  # POSIXct column in a data.table preserves timezone and immutability.
  ts <- as.POSIXct(
    c("2020-01-01 00:00:00", "2020-01-02 00:00:00", "2020-01-03 00:00:00"),
    tz = "UTC"
  )
  dt_ts <- data.table::data.table(g = "a", stamp = ts[c(1L, 3L)])
  snap_ts <- serialize(dt_ts, NULL)
  gaps_ts <- whep::key_lattice_gaps(dt_ts, list(stamp = ts), .by = "g")
  testthat::expect_equal(gaps_ts$stamp, ts[[2L]])
  testthat::expect_identical(serialize(dt_ts, NULL), snap_ts)
})

testthat::test_that("key_lattice_gaps preserves user columns named .kl_in_w or n_keys", {
  # User column named .kl_in_w in .by.
  tbl_kl_by <- tibble::tibble(
    .kl_in_w = c(2000L, 2000L, 2001L),
    month = c(1L, 2L, 1L)
  )
  gaps_by <- whep::key_lattice_gaps(
    tbl_kl_by,
    list(month = 1:2),
    .by = ".kl_in_w"
  )
  testthat::expect_equal(nrow(gaps_by), 1L)
  testthat::expect_named(gaps_by, c(".kl_in_w", "month"))
  testthat::expect_identical(gaps_by$.kl_in_w, 2001L)
  testthat::expect_identical(gaps_by$month, 2L)

  # User column named .kl_in_w in expected keys.
  tbl_kl_key <- tibble::tibble(
    year = c(2000L, 2000L, 2001L),
    .kl_in_w = c(1L, 2L, 1L)
  )
  gaps_key <- whep::key_lattice_gaps(
    tbl_kl_key,
    list(.kl_in_w = 1:2),
    .by = "year"
  )
  testthat::expect_equal(nrow(gaps_key), 1L)
  testthat::expect_named(gaps_key, c("year", ".kl_in_w"))
  testthat::expect_identical(gaps_key$year, 2001L)
  testthat::expect_identical(gaps_key$.kl_in_w, 2L)

  # User column named n_keys in .by (both data.table and dplyr fallback paths).
  tbl_nk_dt <- tibble::tibble(
    n_keys = c("a", "a", "b"),
    month = c(1L, 2L, 1L)
  )
  gaps_nk_dt <- whep::key_lattice_gaps(
    tbl_nk_dt,
    list(month = 1:2),
    .by = "n_keys"
  )
  testthat::expect_equal(nrow(gaps_nk_dt), 1L)
  testthat::expect_identical(gaps_nk_dt$n_keys, "b")
  testthat::expect_identical(gaps_nk_dt$month, 2L)

  tbl_nk_fac <- tibble::tibble(
    n_keys = factor(c("a", "a", "b")),
    qtr = factor(c("Q1", "Q2", "Q1"))
  )
  gaps_nk_fac <- whep::key_lattice_gaps(
    tbl_nk_fac,
    list(qtr = factor(c("Q1", "Q2"))),
    .by = "n_keys"
  )
  testthat::expect_equal(nrow(gaps_nk_fac), 1L)
  testthat::expect_equal(as.character(gaps_nk_fac$n_keys), "b")
  testthat::expect_equal(as.character(gaps_nk_fac$qtr), "Q2")
})

testthat::test_that("key_lattice_gaps and check_keys_complete abort consistently on type-mismatched keys", {
  df_full <- tibble::tibble(year = 2000L, month = c("1", "2"))
  df_miss <- tibble::tibble(year = 2000L, month = "1")
  df_empty <- tibble::tibble(year = integer(), month = character())

  # Stage 1 (full), Stage 3 (missing), and 0-row grouped must all abort
  # consistently on incompatible key types (<character> vs <integer>).
  testthat::expect_error(
    whep::key_lattice_gaps(df_full, list(month = 1:2), .by = "year"),
    class = "vctrs_error_incompatible_type"
  )
  testthat::expect_error(
    whep::key_lattice_gaps(df_miss, list(month = 1:2), .by = "year"),
    class = "vctrs_error_incompatible_type"
  )
  testthat::expect_error(
    whep::key_lattice_gaps(df_empty, list(month = 1:2), .by = "year"),
    class = "vctrs_error_incompatible_type"
  )
  testthat::expect_error(
    whep::check_keys_complete(df_full, list(month = 1:2), .by = "year"),
    class = "vctrs_error_incompatible_type"
  )
  testthat::expect_error(
    whep::check_keys_complete(df_miss, list(month = 1:2), .by = "year"),
    class = "vctrs_error_incompatible_type"
  )

  # Other incompatible pairs (Date vs integer, factor vs integer) also abort
  # even when full.
  df_date <- tibble::tibble(
    year = 2000L,
    day = as.Date(c("1970-01-02", "1970-01-03"))
  )
  testthat::expect_error(
    whep::key_lattice_gaps(df_date, list(day = 1:2), .by = "year"),
    class = "vctrs_error_incompatible_type"
  )
  df_fac <- tibble::tibble(year = 2000L, month = factor(c("1", "2")))
  testthat::expect_error(
    whep::key_lattice_gaps(df_fac, list(month = 1:2), .by = "year"),
    class = "vctrs_error_incompatible_type"
  )

  # Compatible mixed types (double vs integer, factor vs character) still pass
  # cleanly on complete lattices.
  testthat::expect_equal(
    nrow(whep::key_lattice_gaps(
      tibble::tibble(year = 2000L, month = c(1, 2)),
      list(month = 1:2),
      .by = "year"
    )),
    0L
  )
  testthat::expect_equal(
    nrow(whep::key_lattice_gaps(
      tibble::tibble(year = 2000L, label = factor(c("a", "b"))),
      list(label = c("a", "b")),
      .by = "year"
    )),
    0L
  )
})
