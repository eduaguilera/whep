# test_clean_faostat.R — unit tests for R/clean_faostat.R helpers

# -- Fixtures ------------------------------------------------------------------

.make_constant_series <- function() {
  tibble::tibble(
    area = "Smallland",
    item_prod = "Minor crop",
    year = 2000:2010,
    value = 100
  )
}

.make_tail_series <- function() {
  # Rising trend 2000-2005, then a flat carry-forward tail 2005-2010.
  tibble::tibble(
    area = "Bigland",
    item_prod = "Wheat",
    year = 2000:2010,
    value = c(10, 20, 30, 40, 50, 60, 60, 60, 60, 60, 60)
  )
}

# -- smooth_carry_forward: constant series -------------------------------------

test_that(".smooth_carry_forward leaves a constant series unchanged", {
  by <- c("area", "item_prod")

  flagged <- .make_constant_series() |>
    whep:::.flag_cf_and_spikes(by = by)

  # Sanity: a nonzero constant tail is entirely flagged as carry-forward.
  expect_true(all(flagged$qc_carry_forward))

  smoothed <- whep:::.smooth_carry_forward(flagged, by = by) |>
    tibble::as_tibble()

  expect_false(any(is.nan(smoothed$value)))
  expect_equal(smoothed$value, rep(100, 11))
})

# -- smooth_carry_forward: genuine carry-forward tail --------------------------

test_that(".smooth_carry_forward smooths a flat tail via anchor trend", {
  by <- c("area", "item_prod")

  flagged <- .make_tail_series() |>
    whep:::.flag_cf_and_spikes(by = by)

  smoothed <- whep:::.smooth_carry_forward(flagged, by = by) |>
    tibble::as_tibble()

  expect_false(any(is.nan(smoothed$value)))
  # Non-flagged rising rows are untouched.
  keep <- !flagged$qc_carry_forward
  expect_equal(smoothed$value[keep], flagged$value[keep])
  # The flat tail (years 2005-2010) is replaced by the anchor trend
  # value = 10 * (year - 2000) + 10, extrapolated past the last anchor.
  tail <- flagged$qc_carry_forward
  expect_equal(
    smoothed$value[tail],
    10 * (smoothed$year[tail] - 2000) + 10
  )
})

test_that(".collapse_qc_flags bitmask matches all flag combinations and NA", {
  df <- tibble::tibble(
    qc_carry_forward = c(
      FALSE,
      TRUE,
      FALSE,
      TRUE,
      FALSE,
      TRUE,
      FALSE,
      TRUE,
      NA
    ),
    qc_spike = c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, TRUE),
    qc_fodder_break = c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, NA)
  )
  out <- suppressMessages(whep:::.collapse_qc_flags(data.table::copy(df)))
  expect_equal(
    out$qc_flag,
    c(
      NA_character_,
      "carry_forward",
      "spike",
      "carry_forward;spike",
      "fodder_break",
      "carry_forward;fodder_break",
      "spike;fodder_break",
      "carry_forward;spike;fodder_break",
      "spike"
    )
  )
  expect_false(any(
    c("qc_carry_forward", "qc_spike", "qc_fodder_break") %in% names(out)
  ))

  one_col <- tibble::tibble(qc_spike = c(FALSE, TRUE, NA))
  out_one <- suppressMessages(whep:::.collapse_qc_flags(one_col))
  expect_equal(out_one$qc_flag, c(NA_character_, "spike", NA_character_))

  no_col <- tibble::tibble(value = c(1, 2))
  out_none <- suppressMessages(whep:::.collapse_qc_flags(no_col))
  expect_equal(out_none$qc_flag, c(NA_character_, NA_character_))

  two_col <- tibble::tribble(
    ~id , ~qc_carry_forward , ~qc_fodder_break ,
    1L  , FALSE             , FALSE            ,
    2L  , TRUE              , FALSE            ,
    3L  , FALSE             , TRUE             ,
    4L  , TRUE              , TRUE
  )
  out_two <- suppressMessages(whep:::.collapse_qc_flags(two_col))
  testthat::expect_equal(out_two$id, 1:4)
  testthat::expect_equal(
    out_two$qc_flag,
    c(
      NA_character_,
      "carry_forward",
      "fodder_break",
      "carry_forward;fodder_break"
    )
  )
  testthat::expect_false(any(
    c("qc_carry_forward", "qc_fodder_break") %in% names(out_two)
  ))

  empty_flags <- tibble::tibble(
    id = integer(),
    qc_carry_forward = logical(),
    qc_spike = logical()
  )
  out_ef <- suppressMessages(whep:::.collapse_qc_flags(empty_flags))
  testthat::expect_identical(nrow(out_ef), 0L)
  testthat::expect_identical(names(out_ef), c("id", "qc_flag"))
  testthat::expect_type(out_ef$qc_flag, "character")

  empty_plain <- tibble::tibble(id = integer())
  out_ep <- suppressMessages(whep:::.collapse_qc_flags(empty_plain))
  testthat::expect_identical(nrow(out_ep), 0L)
  testthat::expect_identical(names(out_ep), c("id", "qc_flag"))
  testthat::expect_type(out_ep$qc_flag, "character")
})

# -- .fodder_items & .flag_fodder_break ---------------------------------------

testthat::test_that(".fodder_items lists the 7 EU fodder reclassification items", {
  items <- whep:::.fodder_items
  testthat::expect_type(items, "character")
  testthat::expect_length(items, 7L)
  testthat::expect_false(anyNA(items))
  testthat::expect_identical(anyDuplicated(items), 0L)
  testthat::expect_true("Turnips for fodder" %in% items)
  testthat::expect_true("Forage products" %in% items)
})

testthat::test_that(".flag_fodder_break flags all fodder items only in 1984-1985", {
  items <- whep:::.fodder_items
  df <- tidyr::expand_grid(
    item_prod = c(items, "Wheat", NA_character_),
    year = c(1983L, 1984L, 1985L, 1986L, NA_integer_)
  ) |>
    dplyr::mutate(value = 100)

  out <- suppressMessages(whep:::.flag_fodder_break(df))
  expected <- out$item_prod %in% items & out$year %in% c(1984L, 1985L)
  testthat::expect_identical(out$qc_fodder_break, expected)
  testthat::expect_identical(sum(out$qc_fodder_break), 14L)
  testthat::expect_false(anyNA(out$qc_fodder_break))

  # Double year values and custom item_col work on data.table input too.
  dt_cbs <- data.table::data.table(
    year = c(1984, 1985, 1986),
    item_cbs = c("Forage products", "Wheat", "Forage products"),
    value = c(10, 20, 30)
  )
  out_cbs <- suppressMessages(
    whep:::.flag_fodder_break(dt_cbs, item_col = "item_cbs")
  )
  testthat::expect_identical(out_cbs$qc_fodder_break, c(TRUE, FALSE, FALSE))
})

testthat::test_that(".flag_fodder_break handles 0-row inputs cleanly without warnings or caller mutation", {
  empty_tb <- tibble::tibble(
    item_prod = character(),
    year = integer(),
    value = double()
  )
  testthat::expect_no_warning(
    out_tb1 <- suppressMessages(whep:::.flag_fodder_break(empty_tb))
  )
  testthat::expect_identical(nrow(out_tb1), 0L)
  testthat::expect_true("qc_fodder_break" %in% names(out_tb1))
  testthat::expect_type(out_tb1$qc_fodder_break, "logical")
  testthat::expect_true(tibble::is_tibble(empty_tb))
  testthat::expect_false("qc_fodder_break" %in% names(empty_tb))

  # Calling again on the same 0-row tibble must not trigger a shallow copy.
  testthat::expect_no_warning(
    out_tb2 <- suppressMessages(whep:::.flag_fodder_break(empty_tb))
  )
  testthat::expect_identical(nrow(out_tb2), 0L)

  # Unallocated 0-row data.table (e.g. from dplyr::filter) warns under raw :=
  # without an explicit copy/early return.
  empty_dt_shallow <- dplyr::filter(
    data.table::data.table(
      item_prod = "Forage products",
      year = 1984L,
      value = 10
    ),
    FALSE
  )
  testthat::expect_no_warning(
    out_shallow <- suppressMessages(whep:::.flag_fodder_break(empty_dt_shallow))
  )
  testthat::expect_identical(nrow(out_shallow), 0L)
  testthat::expect_type(out_shallow$qc_fodder_break, "logical")
  testthat::expect_false("qc_fodder_break" %in% names(empty_dt_shallow))

  # Non-empty caller data.table must not be mutated in place.
  dt_orig <- data.table::data.table(
    item_prod = c("Forage products", "Wheat"),
    year = c(1984L, 1984L),
    value = c(10, 20)
  )
  testthat::expect_no_warning(
    out_dt <- suppressMessages(whep:::.flag_fodder_break(dt_orig))
  )
  testthat::expect_identical(out_dt$qc_fodder_break, c(TRUE, FALSE))
  testthat::expect_false("qc_fodder_break" %in% names(dt_orig))
})

# -- .flag_cf_and_spikes ------------------------------------------------------

testthat::test_that(".flag_cf_and_spikes detects carry-forward tails and respects rules", {
  by <- c("area", "item_prod")
  df <- tibble::tribble(
    ~area , ~item_prod , ~year , ~value   ,
    "A"   , "tail3"    , 2000L ,       10 ,
    "A"   , "tail3"    , 2001L ,       50 ,
    "A"   , "tail3"    , 2002L ,       50 ,
    "A"   , "tail3"    , 2003L ,       50 ,
    "A"   , "midrun"   , 2000L ,       50 ,
    "A"   , "midrun"   , 2001L ,       50 ,
    "A"   , "midrun"   , 2002L ,       50 ,
    "A"   , "midrun"   , 2003L ,       60 ,
    "A"   , "short2"   , 2000L ,       10 ,
    "A"   , "short2"   , 2001L ,       50 ,
    "A"   , "short2"   , 2002L ,       50 ,
    "A"   , "zeros"    , 2000L ,        0 ,
    "A"   , "zeros"    , 2001L ,        0 ,
    "A"   , "zeros"    , 2002L ,        0 ,
    "A"   , "nas"      , 2000L , NA_real_ ,
    "A"   , "nas"      , 2001L , NA_real_ ,
    "A"   , "nas"      , 2002L , NA_real_ ,
    "A"   , "nabreak"  , 2000L ,       50 ,
    "A"   , "nabreak"  , 2001L , NA_real_ ,
    "A"   , "nabreak"  , 2002L ,       50 ,
    "A"   , "nabreak"  , 2003L ,       50 ,
    "A"   , "neg"      , 2000L ,      -25 ,
    "A"   , "neg"      , 2001L ,      -25 ,
    "A"   , "neg"      , 2002L ,      -25
  )

  # Shuffle rows to verify sorting by c(by, time_col).
  shuffled <- df[rev(seq_len(nrow(df))), ]
  out <- suppressMessages(whep:::.flag_cf_and_spikes(shuffled, by = by)) |>
    tibble::as_tibble()

  by_item <- function(nm) {
    dplyr::filter(out, .data$item_prod == nm)$qc_carry_forward
  }
  testthat::expect_identical(by_item("tail3"), c(FALSE, TRUE, TRUE, TRUE))
  testthat::expect_identical(by_item("midrun"), c(FALSE, FALSE, FALSE, FALSE))
  testthat::expect_identical(by_item("short2"), c(FALSE, FALSE, FALSE))
  testthat::expect_identical(by_item("zeros"), c(FALSE, FALSE, FALSE))
  testthat::expect_identical(by_item("nas"), c(FALSE, FALSE, FALSE))
  testthat::expect_identical(by_item("nabreak"), c(FALSE, FALSE, FALSE, FALSE))
  testthat::expect_identical(by_item("neg"), c(TRUE, TRUE, TRUE))

  # Custom min_run = 2L flags the 2-year tail and the post-NA 2-year tail.
  out2 <- suppressMessages(
    whep:::.flag_cf_and_spikes(df, by = by, min_run = 2L)
  ) |>
    tibble::as_tibble()
  testthat::expect_identical(
    dplyr::filter(out2, .data$item_prod == "short2")$qc_carry_forward,
    c(FALSE, TRUE, TRUE)
  )
  testthat::expect_identical(
    dplyr::filter(out2, .data$item_prod == "nabreak")$qc_carry_forward,
    c(FALSE, FALSE, TRUE, TRUE)
  )
})

testthat::test_that(".flag_cf_and_spikes enforces spike thresholds and group isolation", {
  by <- c("area", "item_prod")
  df <- tibble::tribble(
    ~area , ~item_prod , ~year , ~value   ,
    "A"   , "up"       , 2000L ,     2000 ,
    "A"   , "up"       , 2001L ,    25000 ,
    "A"   , "up"       , 2002L ,    25000 ,
    "A"   , "up"       , 2003L ,    25000 ,
    "A"   , "down"     , 2000L ,    25000 ,
    "A"   , "down"     , 2001L ,     2000 ,
    "A"   , "exact"    , 2000L ,     2000 ,
    "A"   , "exact"    , 2001L ,    20000 ,
    "A"   , "exact"    , 2002L ,     2000 ,
    "A"   , "minbound" , 2000L ,     1000 ,
    "A"   , "minbound" , 2001L ,    50000 ,
    "A"   , "minbound" , 2002L ,     1000 ,
    "A"   , "zero_na"  , 2000L ,        0 ,
    "A"   , "zero_na"  , 2001L ,    50000 ,
    "A"   , "zero_na"  , 2002L , NA_real_ ,
    "A"   , "zero_na"  , 2003L ,    50000 ,
    "B"   , "isolated" , 2000L ,     2000 ,
    "B"   , "isolated" , 2001L ,     2100
  )

  out <- suppressMessages(whep:::.flag_cf_and_spikes(df, by = by)) |>
    tibble::as_tibble()
  sp_of <- function(nm) dplyr::filter(out, .data$item_prod == nm)$qc_spike

  # Upward spike at 2001 also starts a 3-year carry-forward tail.
  testthat::expect_identical(sp_of("up"), c(FALSE, TRUE, FALSE, FALSE))
  testthat::expect_identical(
    dplyr::filter(out, .data$item_prod == "up")$qc_carry_forward,
    c(FALSE, TRUE, TRUE, TRUE)
  )
  # Downward spike at 2001.
  testthat::expect_identical(sp_of("down"), c(FALSE, TRUE))
  # Exact ratio 10 and 0.1 are NOT flagged (strict inequality).
  testthat::expect_identical(sp_of("exact"), c(FALSE, FALSE, FALSE))
  # prev == 1000 or val == 1000 fails strict > spike_min.
  testthat::expect_identical(sp_of("minbound"), c(FALSE, FALSE, FALSE))
  # Zero denominator and NA neighbors never flag.
  testthat::expect_identical(sp_of("zero_na"), c(FALSE, FALSE, FALSE, FALSE))
  # First row of group B does not compare against last row of group A.
  testthat::expect_identical(sp_of("isolated"), c(FALSE, FALSE))

  # Custom spike_ratio, spike_min, value_col, time_col on data.table input.
  dt_custom <- data.table::data.table(
    grp = c("g1", "g1", "g1"),
    yr = c(2000L, 2001L, 2002L),
    qty = c(200, 700, 150)
  )
  out_c <- suppressMessages(whep:::.flag_cf_and_spikes(
    dt_custom,
    by = "grp",
    spike_ratio = 3,
    spike_min = 100,
    value_col = "qty",
    time_col = "yr"
  ))
  testthat::expect_identical(out_c$qc_spike, c(FALSE, TRUE, TRUE))
  testthat::expect_identical(out_c$qc_carry_forward, c(FALSE, FALSE, FALSE))
})

testthat::test_that(".flag_cf_and_spikes handles 1-row and 0-row inputs", {
  one <- tibble::tibble(
    area = "A",
    item_prod = "W",
    year = 2000L,
    value = 500
  )
  out1_def <- suppressMessages(
    whep:::.flag_cf_and_spikes(one, by = c("area", "item_prod"))
  )
  testthat::expect_identical(out1_def$qc_carry_forward, FALSE)
  testthat::expect_identical(out1_def$qc_spike, FALSE)

  out1_min1 <- suppressMessages(
    whep:::.flag_cf_and_spikes(one, by = c("area", "item_prod"), min_run = 1L)
  )
  testthat::expect_identical(out1_min1$qc_carry_forward, TRUE)
  testthat::expect_identical(out1_min1$qc_spike, FALSE)

  empty <- tibble::tibble(
    area = character(),
    item_prod = character(),
    year = integer(),
    value = double()
  )
  testthat::expect_no_warning(
    out0 <- suppressMessages(
      whep:::.flag_cf_and_spikes(empty, by = c("area", "item_prod"))
    )
  )
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_identical(
    names(out0),
    c("area", "item_prod", "year", "value", "qc_carry_forward", "qc_spike")
  )
  testthat::expect_identical(
    data.table::key(out0),
    c("area", "item_prod", "year")
  )
  testthat::expect_type(out0$qc_carry_forward, "logical")
  testthat::expect_type(out0$qc_spike, "logical")
  testthat::expect_true(tibble::is_tibble(empty))
  testthat::expect_false("qc_carry_forward" %in% names(empty))

  # 0-row shallow data.table and non-empty caller data.table are not mutated.
  empty_dt <- dplyr::filter(
    data.table::data.table(
      area = "A",
      item_prod = "W",
      year = 2000L,
      value = 500
    ),
    FALSE
  )
  testthat::expect_no_warning(
    out0_dt <- suppressMessages(
      whep:::.flag_cf_and_spikes(empty_dt, by = c("area", "item_prod"))
    )
  )
  testthat::expect_identical(nrow(out0_dt), 0L)
  testthat::expect_type(out0_dt$qc_carry_forward, "logical")
  testthat::expect_type(out0_dt$qc_spike, "logical")
  testthat::expect_false("qc_carry_forward" %in% names(empty_dt))

  dt_orig <- data.table::data.table(
    area = c("B", "A"),
    item_prod = c("W", "W"),
    year = c(2001L, 2000L),
    value = c(200, 100)
  )
  out_dt <- suppressMessages(
    whep:::.flag_cf_and_spikes(dt_orig, by = c("area", "item_prod"))
  )
  testthat::expect_identical(nrow(out_dt), 2L)
  testthat::expect_false(any(
    c("qc_carry_forward", "qc_spike") %in% names(dt_orig)
  ))
  testthat::expect_identical(dt_orig$area, c("B", "A"))

  # Chained 0-row QC pipeline runs cleanly with zero warnings.
  testthat::expect_no_warning(
    out0_pipe <- suppressMessages(
      empty |>
        whep:::.flag_cf_and_spikes(by = c("area", "item_prod")) |>
        whep:::.flag_fodder_break() |>
        whep:::.collapse_qc_flags()
    )
  )
  testthat::expect_identical(nrow(out0_pipe), 0L)
  testthat::expect_identical(
    names(out0_pipe),
    c("area", "item_prod", "year", "value", "qc_flag")
  )
  testthat::expect_type(out0_pipe$qc_flag, "character")
})

# -- .smooth_carry_forward: additional branches --------------------------------

testthat::test_that(".smooth_carry_forward clamps downward trend at zero and windows anchor_years", {
  # Falling trend: 2000..2002 = 30, 20, 10 -> linear fit gives 0, -10, -20
  # clamped to 0.
  falling <- tibble::tibble(
    area = "Downland",
    year = 2000:2005,
    value = c(30, 20, 10, 10, 10, 10),
    qc_carry_forward = c(FALSE, FALSE, FALSE, TRUE, TRUE, TRUE)
  )
  out_fall <- whep:::.smooth_carry_forward(falling, by = "area") |>
    tibble::as_tibble()
  testthat::expect_equal(out_fall$value, c(30, 20, 10, 0, 0, 0))
  testthat::expect_false(any(startsWith(names(out_fall), ".")))

  # Kinked trend: 2000..2002 flat at 10, 2003..2005 rising +10/yr (10, 20, 30).
  # With anchor_years = 3L, only 2003..2005 fit the line -> 2006..2008 = 40, 50, 60.
  kinked <- tibble::tibble(
    area = "Kinkland",
    year = 2000:2008,
    value = c(10, 10, 10, 10, 20, 30, 30, 30, 30),
    qc_carry_forward = c(rep(FALSE, 6L), TRUE, TRUE, TRUE)
  )
  out_kink <- whep:::.smooth_carry_forward(
    kinked,
    by = "area",
    anchor_years = 3L
  ) |>
    tibble::as_tibble()
  testthat::expect_equal(
    out_kink$value[out_kink$year >= 2006L],
    c(40, 50, 60)
  )
})

testthat::test_that(".smooth_carry_forward handles 1-anchor, 0-anchor NA, unsorted groups, and custom cols", {
  df <- tibble::tribble(
    ~grp       , ~yr   , ~qty     , ~qc_carry_forward ,
    "one_pos"  , 2000L ,       42 , FALSE             ,
    "one_pos"  , 2001L ,       99 , TRUE              ,
    "one_pos"  , 2002L ,       99 , TRUE              ,
    "one_neg"  , 2000L ,      -10 , FALSE             ,
    "one_neg"  , 2001L ,       50 , TRUE              ,
    "all_na"   , 2000L , NA_real_ , FALSE             ,
    "all_na"   , 2001L ,       75 , TRUE              ,
    "all_na"   , 2002L ,       75 , TRUE              ,
    "na_flags" , 2000L ,       10 , NA                ,
    "na_flags" , 2001L , NA_real_ , FALSE             ,
    "na_flags" , 2002L ,       30 , FALSE             ,
    "na_flags" , 2003L ,       30 , TRUE
  )
  # Pass reversed rows to check internal sorting.
  out <- whep:::.smooth_carry_forward(
    df[rev(seq_len(nrow(df))), ],
    by = "grp",
    value_col = "qty",
    time_col = "yr"
  ) |>
    tibble::as_tibble()

  vals <- function(g) dplyr::filter(out, .data$grp == g)$qty
  # Single positive anchor holds flat at anchor value.
  testthat::expect_equal(vals("one_pos"), c(42, 42, 42))
  # Single negative anchor clamps smoothed value to 0, leaving anchor untouched.
  testthat::expect_equal(vals("one_neg"), c(-10, 0))
  # No non-NA anchor leaves carry-forward rows unchanged without NaN.
  testthat::expect_equal(vals("all_na"), c(NA_real_, 75, 75))
  # NA flag treated as FALSE; NA value skipped as anchor; line through
  # (2000, 10) & (2002, 30) gives 40 at 2003.
  testthat::expect_equal(vals("na_flags"), c(10, NA_real_, 30, 40))

  # 0-row data.table input returns 0-row data.table cleanly.
  empty_dt <- data.table::data.table(
    grp = character(),
    yr = integer(),
    qty = double(),
    qc_carry_forward = logical()
  )
  out0 <- whep:::.smooth_carry_forward(
    empty_dt,
    by = "grp",
    value_col = "qty",
    time_col = "yr"
  )
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_identical(
    names(out0),
    c("grp", "yr", "qty", "qc_carry_forward")
  )
})

# -- End-to-end QC pipeline & .qc_summary --------------------------------------

testthat::test_that("QC flagging and collapsing pipeline combines all three tags", {
  df <- tibble::tribble(
    ~area   , ~item_prod        , ~year , ~value ,
    "Spain" , "Forage products" , 1983L ,   2000 ,
    "Spain" , "Forage products" , 1984L ,  30000 ,
    "Spain" , "Forage products" , 1985L ,  30000 ,
    "Spain" , "Forage products" , 1986L ,  30000
  )

  out <- suppressMessages(
    df |>
      whep:::.flag_cf_and_spikes(by = c("area", "item_prod")) |>
      whep:::.flag_fodder_break() |>
      whep:::.collapse_qc_flags()
  ) |>
    tibble::as_tibble()

  testthat::expect_identical(
    out$qc_flag,
    c(
      NA_character_,
      "carry_forward;spike;fodder_break",
      "carry_forward;fodder_break",
      "carry_forward"
    )
  )
})

testthat::test_that(".qc_summary reports missing column, zero flags, breakdown, and empty input", {
  # Missing qc_flag column -> info alert, returns invisible(NULL).
  msg_no_col <- testthat::capture_messages(
    res_no_col <- whep:::.qc_summary(tibble::tibble(x = 1:3), label = "Prod")
  )
  testthat::expect_null(res_no_col)
  testthat::expect_true(any(grepl("Prod: no qc_flag column found", msg_no_col)))

  # Zero flagged rows -> prints summary with 0 (0%) and no breakdown lines.
  msg_zero <- testthat::capture_messages(
    res_zero <- whep:::.qc_summary(
      tibble::tibble(qc_flag = rep(NA_character_, 4L)),
      label = "Clean"
    )
  )
  testthat::expect_null(res_zero)
  testthat::expect_true(any(grepl("QC summary: Clean", msg_zero)))
  testthat::expect_true(any(grepl("Total rows: 4", msg_zero)))
  testthat::expect_true(any(grepl("Flagged:\\s+0 \\(0%\\)", msg_zero)))

  # Combined semicolon tags are split and counted per tag.
  df_flags <- tibble::tibble(
    qc_flag = c(
      NA_character_,
      "carry_forward",
      "carry_forward;spike",
      "fodder_break"
    )
  )
  msg_brk <- testthat::capture_messages(
    res_brk <- whep:::.qc_summary(df_flags, label = "CBS")
  )
  testthat::expect_null(res_brk)
  testthat::expect_true(any(grepl("QC summary: CBS", msg_brk)))
  testthat::expect_true(any(grepl("Flagged:\\s+3 \\(75%\\)", msg_brk)))
  testthat::expect_true(any(grepl("carry_forward: 2", msg_brk)))
  testthat::expect_true(any(grepl("spike: 1", msg_brk)))
  testthat::expect_true(any(grepl("fodder_break: 1", msg_brk)))

  # Empty tibble with qc_flag does not error and prints 0 (0%), not NaN%.
  msg_empty <- testthat::capture_messages(
    res_empty <- whep:::.qc_summary(
      tibble::tibble(qc_flag = character()),
      label = "Empty"
    )
  )
  testthat::expect_null(res_empty)
  testthat::expect_true(any(grepl("Total rows: 0", msg_empty)))
  testthat::expect_true(any(grepl("Flagged:\\s+0 \\(0%\\)", msg_empty)))
  testthat::expect_false(any(grepl("NaN%", msg_empty, fixed = TRUE)))
})

testthat::test_that(".collapse_qc_flags and .smooth_carry_forward do not mutate callers or drop caller dot-columns", {
  df1 <- tibble::tibble(
    area_code = c(203L, 203L),
    item_code = c(15L, 15L),
    element = c("production", "production"),
    year = c(2011L, 2010L),
    value = c(100, 100),
    qc_carry_forward = c(TRUE, FALSE),
    qc_spike = c(FALSE, TRUE)
  )
  snap1 <- serialize(df1, NULL)
  out1 <- suppressMessages(whep:::.collapse_qc_flags(df1))
  testthat::expect_true(tibble::is_tibble(df1))
  testthat::expect_false(data.table::is.data.table(df1))
  testthat::expect_identical(serialize(df1, NULL), snap1)
  testthat::expect_identical(out1$qc_flag, c("carry_forward", "spike"))

  dt1 <- data.table::as.data.table(df1)
  snap_dt1 <- serialize(dt1, NULL)
  invisible(suppressMessages(whep:::.collapse_qc_flags(dt1)))
  testthat::expect_identical(serialize(dt1, NULL), snap_dt1)

  # Unordered tibble with a dot-prefixed caller column (.row_id)
  df2 <- tibble::tibble(
    area_code = rep(203L, 5L),
    item_code = rep(15L, 5L),
    element = rep("production", 5L),
    year = c(2014L, 2012L, 2011L, 2013L, 2010L),
    value = c(160, 120, 120, 120, 100),
    qc_carry_forward = c(FALSE, TRUE, TRUE, TRUE, FALSE),
    .row_id = 1L:5L
  )
  snap2 <- serialize(df2, NULL)
  out2 <- whep:::.smooth_carry_forward(
    df2,
    by = c("area_code", "item_code", "element")
  )
  testthat::expect_true(tibble::is_tibble(df2))
  testthat::expect_false(data.table::is.data.table(df2))
  testthat::expect_identical(serialize(df2, NULL), snap2)
  testthat::expect_true(".row_id" %in% names(out2))
  testthat::expect_identical(out2$.row_id, c(5L, 3L, 2L, 4L, 1L))
  testthat::expect_false(any(
    c(
      ".val",
      ".time",
      ".is_cf",
      ".anchor",
      ".n_anchor",
      ".anchor_start",
      ".use_anchor",
      ".slope",
      ".intercept",
      ".smoothed"
    ) %in%
      names(out2)
  ))

  dt2 <- data.table::as.data.table(df2)
  snap_dt2 <- serialize(dt2, NULL)
  out_dt2 <- whep:::.smooth_carry_forward(
    dt2,
    by = c("area_code", "item_code", "element")
  )
  testthat::expect_identical(serialize(dt2, NULL), snap_dt2)
  testthat::expect_true(".row_id" %in% names(out_dt2))
})
